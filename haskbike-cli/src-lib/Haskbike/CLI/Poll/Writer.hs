{-# LANGUAGE DeriveAnyClass #-}

-- | Single-writer, bounded, outage-resilient write buffer for polled API responses.

module Haskbike.CLI.Poll.Writer
     ( BufferPolicy (..)
     , BufferStats (..)
     , CloseMode (DrainAll, DrainWhileAvailable)
     , OutageState (..)
     , OutageSummary (..)
     , PollException (FullQueue, PermanentDbFailure)
     , WriteBuffer
     , WriteItem (WriteQueryLog, WriteStationInformation, WriteStationStatus, WriteSystemInformation)
     , closeWriteBuffer
     , defaultBufferPolicy
     , enqueueWrite
     , newWriteBuffer
     , nextBackoffMicros
     , readBufferStats
     , recordFailure
     , recordSuccess
     , runWriteBuffer
     ) where

import           Control.Concurrent.STM                 ( STM, TVar, atomically, check, modifyTVar', newTVarIO, orElse,
                                                          readTVar, registerDelay, retry, writeTVar )
import           Control.Exception                      ( Exception, SomeException, throwIO )
import           Control.Monad                          ( when )

import           Data.List                              ( minimumBy )
import           Data.Maybe                             ( catMaybes, isJust )
import           Data.Ord                               ( comparing )
import qualified Data.Sequence                          as Seq
import           Data.Text                              ( Text )
import qualified Data.Text                              as T
import           Data.Time                              ( NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime )
import           Data.Typeable                          ( Typeable )

import           Database.Beam.Postgres                 ( Pg )

import           Effectful

import           Haskbike.API.ResponseWrapper
import qualified Haskbike.API.StationInformation        as AT
import qualified Haskbike.API.StationStatus             as AT
import qualified Haskbike.API.SystemInformation         as AT
import           Haskbike.CLI.Options                   ( PopulateStatusChangesOpt (..) )
import           Haskbike.Database.BikeShare            ( bikeshareStationStatusChanges )
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Error                ( DbFailureKind (..), PermanentReason, classifyDbException )
import           Haskbike.Database.Operations           ( insertStationInformationHistoricPg, insertStationStatusPg,
                                                          insertSystemInformationIdempotentPg,
                                                          insertSystemInformationPg, populateChangedStationStatusTable,
                                                          queryTableNonEmptyPg )
import           Haskbike.Database.Operations.QueryLogs ( insertQueryLogIdempotentPg, insertQueryLogPg )
import           Haskbike.Database.Tables.QueryLogs     ( QueryLog, QueryResult (..) )
import           Haskbike.Effects.Database              ( Database, withPostgresTransaction )
import           Haskbike.Effects.Log                   ( Log, logDebug, logError, logInfo, logWarning )

import           UnliftIO                               ( try )


data BufferPolicy = BufferPolicy
  { bpEndpointCapacity      :: !Int
  , bpQueryLogCapacity      :: !Int
  , bpInitialBackoffMicros  :: !Int
  , bpMaxBackoffMicros      :: !Int
  , bpShutdownDrainMicros   :: !Int
  , bpOutageLogIntervalSecs :: !Int
  } deriving (Eq, Show)

defaultBufferPolicy :: BufferPolicy
defaultBufferPolicy = BufferPolicy
  { bpEndpointCapacity      = 240
  , bpQueryLogCapacity      = 720
  , bpInitialBackoffMicros  = 1_000_000
  , bpMaxBackoffMicros      = 30_000_000
  , bpShutdownDrainMicros   = 10_000_000
  , bpOutageLogIntervalSecs = 60
  }

data CloseMode
  = DrainAll
  | DrainWhileAvailable
  deriving (Eq, Show)

data BufferStats = BufferStats
  { bsPendingStartup :: !Bool
  , bsInfoDepth      :: !Int
  , bsStatusDepth    :: !Int
  , bsSystemDepth    :: !Int
  , bsQueryLogDepth  :: !Int
  } deriving (Eq, Show)

data PollException
  = FullQueue !EndpointQueried
  | PermanentDbFailure !Text !PermanentReason
  deriving (Show, Typeable, Exception)


data OutageState
  = DbHealthy
  | DbUnavailable
      { ouSince        :: !UTCTime
      , ouLastLoggedAt :: !UTCTime
      , ouAttempts     :: !Int
      , ouNextDelayUs  :: !Int
      }
  deriving (Eq, Show)

data OutageSummary = OutageSummary
  { osDuration :: !NominalDiffTime
  , osAttempts :: !Int
  } deriving (Eq, Show)

-- | Exponential backoff capped at 'bpMaxBackoffMicros', saturating instead of overflowing.
nextBackoffMicros :: BufferPolicy -> Int -> Int
nextBackoffMicros policy cur
  | cur <= 0 = 0
  | cur >= maxUs = maxUs
  | cur > maxUs `div` 2 = maxUs
  | otherwise = cur * 2
  where
    maxUs = bpMaxBackoffMicros policy

recordFailure :: BufferPolicy -> UTCTime -> OutageState -> (OutageState, Int, Bool)
recordFailure policy now = \case
  DbHealthy ->
    let initial = bpInitialBackoffMicros policy
        state = DbUnavailable
          { ouSince        = now
          , ouLastLoggedAt = now
          , ouAttempts     = 1
          , ouNextDelayUs  = nextBackoffMicros policy initial
          }
    in (state, initial, True)
  DbUnavailable { ouSince = since, ouLastLoggedAt = lastLoggedAt, ouAttempts = attempts, ouNextDelayUs = nextDelayUs } ->
    let shouldLog = diffUTCTime now lastLoggedAt >= fromIntegral (bpOutageLogIntervalSecs policy)
        state = DbUnavailable
          { ouSince        = since
          , ouLastLoggedAt = if shouldLog then now else lastLoggedAt
          , ouAttempts     = attempts + 1
          , ouNextDelayUs  = nextBackoffMicros policy nextDelayUs
          }
    in (state, nextDelayUs, shouldLog)

recordSuccess :: UTCTime -> OutageState -> (OutageState, Maybe OutageSummary)
recordSuccess _ DbHealthy = (DbHealthy, Nothing)
recordSuccess now DbUnavailable { ouSince = since, ouAttempts = attempts } =
  (DbHealthy, Just OutageSummary { osDuration = diffUTCTime now since, osAttempts = attempts })


newtype ItemId = ItemId Int
  deriving (Eq, Ord, Show)

nextItemId :: ItemId -> ItemId
nextItemId (ItemId n) = ItemId (n + 1)

data Queued a = Queued
  { qId        :: !ItemId
  , qTimestamp :: !UTCTime
  , qAttempted :: !Bool
  , qPayload   :: !a
  }

data StartupWork = StartupWork
  { swId        :: !ItemId
  , swAttempted :: !Bool
  , swPayload   :: !PopulateStatusChangesOpt
  }

data WorkLane
  = LaneStartup
  | LaneInfo
  | LaneSystem
  | LaneStatus
  | LaneQueryLog
  deriving (Eq, Show)

lanePriority :: WorkLane -> Int
lanePriority = \case
  LaneStartup  -> 0
  LaneInfo     -> 1
  LaneSystem   -> 2
  LaneStatus   -> 3
  LaneQueryLog -> 4

data WorkPayload
  = WorkStartup !PopulateStatusChangesOpt
  | WorkInfo !(ResponseWrapper [AT.StationInformation])
  | WorkStatus !(ResponseWrapper [AT.StationStatus])
  | WorkSystem !(ResponseWrapper AT.SystemInformation)
  | WorkQueryLog !QueryResult

data AttemptKind
  = FirstAttempt
  | RetryAttempt
  deriving (Eq, Show)

data PeekedWork = PeekedWork
  { pwLane    :: !WorkLane
  , pwId      :: !ItemId
  , pwPayload :: !WorkPayload
  , pwAttempt :: !AttemptKind
  }

data BufferState = BufferState
  { stCloseMode :: !(Maybe CloseMode)
  , stStartup   :: !(Maybe StartupWork)
  , stInfo      :: !(Seq.Seq (Queued (ResponseWrapper [AT.StationInformation])))
  , stStatus    :: !(Seq.Seq (Queued (ResponseWrapper [AT.StationStatus])))
  , stSystem    :: !(Seq.Seq (Queued (ResponseWrapper AT.SystemInformation)))
  , stQueryLogs :: !(Seq.Seq (Queued QueryResult))
  , stNextId    :: !ItemId
  }

data WriteBuffer = WriteBuffer
  { wbState  :: !(TVar BufferState)
  , wbPolicy :: !BufferPolicy
  }

data WriteItem
  = WriteStationInformation !(ResponseWrapper [AT.StationInformation])
  | WriteStationStatus !(ResponseWrapper [AT.StationStatus])
  | WriteSystemInformation !(ResponseWrapper AT.SystemInformation)
  | WriteQueryLog !QueryResult

data EnqueueOutcome
  = EnqueueClosed
  | EnqueueOk
  | EnqueueFull !EndpointQueried
  | EnqueueWarned !Int !Int
  | EnqueueDropped !Int !Int


newWriteBuffer :: IOE :> es => BufferPolicy -> PopulateStatusChangesOpt -> Eff es WriteBuffer
newWriteBuffer policy startupOpt = do
  let startup = case startupOpt of
        NeverPopulate -> Nothing
        _             -> Just StartupWork { swId = ItemId 0, swAttempted = False, swPayload = startupOpt }
  stateVar <- liftIO $ newTVarIO BufferState
    { stCloseMode = Nothing
    , stStartup   = startup
    , stInfo      = Seq.empty
    , stStatus    = Seq.empty
    , stSystem    = Seq.empty
    , stQueryLogs = Seq.empty
    , stNextId    = ItemId 1
    }
  pure WriteBuffer { wbState = stateVar, wbPolicy = policy }

enqueueWrite :: (Log :> es, IOE :> es) => WriteBuffer -> WriteItem -> Eff es ()
enqueueWrite buf item = do
  outcome <- liftIO $ atomically $ do
    st <- readTVar (wbState buf)
    if isJust (stCloseMode st)
      then pure EnqueueClosed
      else case item of
        WriteStationInformation rw ->
          enqueueEntityLane (wbState buf) (wbPolicy buf) StationInformationEP rw
            stInfo (\s q -> s { stInfo = q })
        WriteStationStatus rw ->
          enqueueEntityLane (wbState buf) (wbPolicy buf) StationStatusEP rw
            stStatus (\s q -> s { stStatus = q })
        WriteSystemInformation rw ->
          enqueueEntityLane (wbState buf) (wbPolicy buf) SystemInformationEP rw
            stSystem (\s q -> s { stSystem = q })
        WriteQueryLog qr -> do
          let cap = bpQueryLogCapacity (wbPolicy buf)
              depth = Seq.length (stQueryLogs st)
              (dropped, lane') = if depth >= cap
                then (True, Seq.drop 1 (stQueryLogs st))
                else (False, stQueryLogs st)
              iid = stNextId st
              queued = Queued { qId = iid, qTimestamp = queryResultTime qr, qAttempted = False, qPayload = qr }
              newDepth = Seq.length lane' + 1
          writeTVar (wbState buf) st { stQueryLogs = lane' Seq.|> queued, stNextId = nextItemId iid }
          pure $ if dropped then EnqueueDropped cap newDepth else EnqueueOk
  case outcome of
    EnqueueClosed -> logDebug "Write buffer is closed; ignoring enqueued item."
    EnqueueOk -> pure ()
    EnqueueFull ep -> do
      logError $ "Write buffer full for " <> T.pack (show ep)
        <> " (capacity " <> T.pack (show (bpEndpointCapacity (wbPolicy buf))) <> "); aborting."
      liftIO $ throwIO (FullQueue ep)
    EnqueueWarned depth cap ->
      logWarning $ "Write buffer for " <> itemLabel item <> " is non-empty: "
        <> T.pack (show depth) <> "/" <> T.pack (show cap) <> " queued."
    EnqueueDropped cap newDepth ->
      logWarning $ "Query log buffer full (capacity " <> T.pack (show cap)
        <> "); dropped oldest entry (depth " <> T.pack (show newDepth) <> ")."

enqueueEntityLane :: TVar BufferState
                  -> BufferPolicy
                  -> EndpointQueried
                  -> ResponseWrapper a
                  -> (BufferState -> Seq.Seq (Queued (ResponseWrapper a)))
                  -> (BufferState -> Seq.Seq (Queued (ResponseWrapper a)) -> BufferState)
                  -> STM EnqueueOutcome
enqueueEntityLane stateVar policy ep rw getLane setLane = do
  st <- readTVar stateVar
  let cap = bpEndpointCapacity policy
      lane = getLane st
      depth = Seq.length lane
  if depth >= cap
    then pure (EnqueueFull ep)
    else do
      let iid = stNextId st
          queued = Queued { qId = iid, qTimestamp = _respLastUpdated rw, qAttempted = False, qPayload = rw }
      writeTVar stateVar (setLane st (lane Seq.|> queued)) { stNextId = nextItemId iid }
      pure $ if depth > 0 then EnqueueWarned depth cap else EnqueueOk

closeWriteBuffer :: IOE :> es => WriteBuffer -> CloseMode -> Eff es ()
closeWriteBuffer buf mode =
  liftIO $ atomically $ modifyTVar' (wbState buf) $ \st -> st { stCloseMode = Just mode }

readBufferStats :: IOE :> es => WriteBuffer -> Eff es BufferStats
readBufferStats buf = liftIO $ atomically $ do
  st <- readTVar (wbState buf)
  pure BufferStats
    { bsPendingStartup = isJust (stStartup st)
    , bsInfoDepth      = Seq.length (stInfo st)
    , bsStatusDepth    = Seq.length (stStatus st)
    , bsSystemDepth    = Seq.length (stSystem st)
    , bsQueryLogDepth  = Seq.length (stQueryLogs st)
    }


attemptOf :: Bool -> AttemptKind
attemptOf True  = RetryAttempt
attemptOf False = FirstAttempt

queryResultTime :: QueryResult -> UTCTime
queryResultTime (QuerySuccess t _)     = t
queryResultTime (QueryFailure t _ _ _) = t

queryResultEndpoint :: QueryResult -> EndpointQueried
queryResultEndpoint (QuerySuccess _ ep)     = ep
queryResultEndpoint (QueryFailure _ ep _ _) = ep

itemLabel :: WriteItem -> Text
itemLabel = \case
  WriteStationInformation _ -> T.pack (show StationInformationEP)
  WriteStationStatus _      -> T.pack (show StationStatusEP)
  WriteSystemInformation _  -> T.pack (show SystemInformationEP)
  WriteQueryLog qr          -> T.pack (show (queryResultEndpoint qr))

workLabel :: PeekedWork -> Text
workLabel work = case pwPayload work of
  WorkStartup _   -> "Startup"
  WorkInfo _      -> T.pack (show StationInformationEP)
  WorkStatus _    -> T.pack (show StationStatusEP)
  WorkSystem _    -> T.pack (show SystemInformationEP)
  WorkQueryLog qr -> T.pack (show (queryResultEndpoint qr))

selectNextWork :: BufferState -> Maybe PeekedWork
selectNextWork st =
  case stStartup st of
    Just sw -> Just PeekedWork
      { pwLane = LaneStartup
      , pwId = swId sw
      , pwPayload = WorkStartup (swPayload sw)
      , pwAttempt = attemptOf (swAttempted sw)
      }
    Nothing -> case candidates of
      [] -> Nothing
      xs -> Just (third (minimumBy (comparing (\(t, l, _) -> (t, lanePriority l))) xs))
  where
    candidates =
      catMaybes
        [ headCandidate LaneInfo     WorkInfo     (stInfo st)
        , headCandidate LaneSystem   WorkSystem   (stSystem st)
        , headCandidate LaneStatus   WorkStatus   (stStatus st)
        , headCandidate LaneQueryLog WorkQueryLog (stQueryLogs st)
        ]
    headCandidate lane wrap seq' = case Seq.viewl seq' of
      Seq.EmptyL -> Nothing
      q Seq.:< _ -> Just
        ( qTimestamp q
        , lane
        , PeekedWork
            { pwLane = lane
            , pwId = qId q
            , pwPayload = wrap (qPayload q)
            , pwAttempt = attemptOf (qAttempted q)
            }
        )
    third (_, _, x) = x

commitWork :: WorkLane -> ItemId -> BufferState -> BufferState
commitWork lane iid st = case lane of
  LaneStartup -> st { stStartup = case stStartup st of
                          Just sw | swId sw == iid -> Nothing
                          other                    -> other
                    }
  LaneInfo     -> st { stInfo = dropHeadIfMatch iid (stInfo st) }
  LaneSystem   -> st { stSystem = dropHeadIfMatch iid (stSystem st) }
  LaneStatus   -> st { stStatus = dropHeadIfMatch iid (stStatus st) }
  LaneQueryLog -> st { stQueryLogs = dropHeadIfMatch iid (stQueryLogs st) }

dropHeadIfMatch :: ItemId -> Seq.Seq (Queued a) -> Seq.Seq (Queued a)
dropHeadIfMatch iid qs = case Seq.viewl qs of
  q Seq.:< rest | qId q == iid -> rest
  _                            -> qs

markAttempted :: WorkLane -> ItemId -> BufferState -> BufferState
markAttempted lane iid st = case lane of
  LaneStartup -> st { stStartup = case stStartup st of
                          Just sw | swId sw == iid -> Just sw { swAttempted = True }
                          other                    -> other
                    }
  LaneInfo     -> st { stInfo = markHeadAttempted iid (stInfo st) }
  LaneSystem   -> st { stSystem = markHeadAttempted iid (stSystem st) }
  LaneStatus   -> st { stStatus = markHeadAttempted iid (stStatus st) }
  LaneQueryLog -> st { stQueryLogs = markHeadAttempted iid (stQueryLogs st) }

markHeadAttempted :: ItemId -> Seq.Seq (Queued a) -> Seq.Seq (Queued a)
markHeadAttempted iid qs = case Seq.viewl qs of
  q Seq.:< rest | qId q == iid ->
    Queued { qId = qId q, qTimestamp = qTimestamp q, qAttempted = True, qPayload = qPayload q } Seq.<| rest
  _ -> qs


runWriteBuffer :: forall es. (Database :> es, Log :> es, IOE :> es) => WriteBuffer -> Eff es ()
runWriteBuffer buf = go DbHealthy False
  where
    policy = wbPolicy buf

    go :: OutageState -> Bool -> Eff es ()
    go outageState drainingBacklog = do
      mWork <- liftIO $ atomically (awaitNextWork buf)
      case mWork of
        Nothing -> pure ()
        Just work -> do
          when (pwAttempt work == RetryAttempt) $
            logDebug $ "[" <> workLabel work <> " :: Retry] Retrying with idempotent write path."
          result <- try (persistWork (pwAttempt work) (pwPayload work)) :: Eff es (Either SomeException Int)
          case result of
            Right rowCount -> onSuccess work rowCount outageState drainingBacklog
            Left someEx    -> onFailure work someEx outageState drainingBacklog

    onSuccess :: PeekedWork -> Int -> OutageState -> Bool -> Eff es ()
    onSuccess work rowCount outageState drainingBacklog = do
      now <- liftIO getCurrentTime
      liftIO $ atomically $ modifyTVar' (wbState buf) (commitWork (pwLane work) (pwId work))
      let (newOutageState, mSummary) = recordSuccess now outageState
      stats <- readBufferStats buf
      case mSummary of
        Just summary ->
          logInfo $ "Database connectivity restored after " <> formatDuration (osDuration summary)
            <> " and " <> T.pack (show (osAttempts summary)) <> " failed attempt(s); remaining backlog: "
            <> formatStats stats
        Nothing -> pure ()
      logInfo $ "[" <> workLabel work <> " :: Insert] Inserted " <> T.pack (show rowCount)
        <> " records into database."
      let wasOutageOrDraining = isJust mSummary || drainingBacklog
          stillDraining = wasOutageOrDraining && totalBacklog stats > 0
      when (wasOutageOrDraining && not stillDraining) $
        logInfo "Database backlog drained."
      go newOutageState stillDraining

    onFailure :: PeekedWork -> SomeException -> OutageState -> Bool -> Eff es ()
    onFailure work someEx outageState _drainingBacklog =
      case classifyDbException someEx of
        Nothing -> liftIO $ throwIO someEx
        Just (DbPermanent reason) -> do
          logError $ "Permanent database failure while persisting " <> workLabel work
            <> ": " <> T.pack (show reason)
          liftIO $ throwIO (PermanentDbFailure (workLabel work) reason)
        Just (DbTransient reason) -> do
          liftIO $ atomically $ modifyTVar' (wbState buf) (markAttempted (pwLane work) (pwId work))
          mCloseMode <- liftIO $ atomically (stCloseMode <$> readTVar (wbState buf))
          stats <- readBufferStats buf
          case mCloseMode of
            Just DrainWhileAvailable -> do
              logWarning $ "Database unavailable during shutdown (" <> T.pack (show reason)
                <> "); abandoning remaining backlog: " <> formatStats stats
              pure ()
            _ -> do
              now <- liftIO getCurrentTime
              let (newOutageState, delayUs, shouldLogWarning) = recordFailure policy now outageState
              case outageState of
                DbHealthy ->
                  logError $ "Database outage detected (" <> T.pack (show reason)
                    <> "). Retrying in " <> formatDelay delayUs <> ". Backlog: " <> formatStats stats
                DbUnavailable {} ->
                  when shouldLogWarning $
                    logWarning $ "Database still unavailable after " <> T.pack (show (ouAttempts newOutageState))
                      <> " attempt(s) over " <> formatDuration (diffUTCTime now (ouSince newOutageState))
                      <> " (" <> T.pack (show reason) <> "). Backlog: " <> formatStats stats
              sleepBeforeRetry delayUs buf >>= \case
                ShutdownDuringBackoff -> do
                  remaining <- readBufferStats buf
                  logWarning $ "Shutdown requested during database outage; abandoning remaining backlog: "
                    <> formatStats remaining
                  pure ()
                RetryDelayElapsed -> go newOutageState True

awaitNextWork :: WriteBuffer -> STM (Maybe PeekedWork)
awaitNextWork buf = do
  st <- readTVar (wbState buf)
  case selectNextWork st of
    Just work -> pure (Just work)
    Nothing
      | isJust (stCloseMode st) -> pure Nothing
      | otherwise -> retry

data RetryWaitOutcome
  = RetryDelayElapsed
  | ShutdownDuringBackoff

sleepBeforeRetry :: IOE :> es => Int -> WriteBuffer -> Eff es RetryWaitOutcome
sleepBeforeRetry delayUs buf = do
  delayVar <- liftIO (registerDelay delayUs)
  liftIO $ atomically $
    (RetryDelayElapsed <$ (readTVar delayVar >>= check))
      `orElse`
    (ShutdownDuringBackoff <$ waitDrainWhileAvailable buf)

waitDrainWhileAvailable :: WriteBuffer -> STM ()
waitDrainWhileAvailable buf = do
  st <- readTVar (wbState buf)
  check (stCloseMode st == Just DrainWhileAvailable)


persistWork :: Database :> es => AttemptKind -> WorkPayload -> Eff es Int
persistWork attemptKind payload = withPostgresTransaction $ case payload of
  WorkStartup NeverPopulate -> pure 0
  WorkStartup AutoPopulate ->
    queryTableNonEmptyPg bikeshareStationStatusChanges >>= \case
      True  -> pure 0
      False -> length <$> populateChangedStationStatusTable
  WorkStartup AlwaysPopulate ->
    length <$> populateChangedStationStatusTable
  WorkInfo rw -> do
    (newerRows, olderRows) <- insertStationInformationHistoricPg (map (_respLastUpdated rw,) (_respData rw))
    _ <- insertQueryLogAttempt attemptKind (QuerySuccess (_respLastUpdated rw) StationInformationEP)
    pure (length newerRows + length olderRows)
  WorkStatus rw -> do
    inserted <- insertStationStatusPg (_respData rw)
    _ <- insertQueryLogAttempt attemptKind (QuerySuccess (_respLastUpdated rw) StationStatusEP)
    pure (length inserted)
  WorkSystem rw -> do
    insertedCount <- case attemptKind of
      FirstAttempt -> insertSystemInformationPg (_respLastUpdated rw) (_respData rw)
      RetryAttempt -> insertSystemInformationIdempotentPg (_respLastUpdated rw) (_respData rw)
    _ <- insertQueryLogAttempt attemptKind (QuerySuccess (_respLastUpdated rw) SystemInformationEP)
    pure insertedCount
  WorkQueryLog qr ->
    length <$> insertQueryLogAttempt attemptKind qr
  where
    insertQueryLogAttempt :: AttemptKind -> QueryResult -> Pg [QueryLog]
    insertQueryLogAttempt FirstAttempt qr = insertQueryLogPg qr
    insertQueryLogAttempt RetryAttempt qr = insertQueryLogIdempotentPg qr


totalBacklog :: BufferStats -> Int
totalBacklog stats =
  (if bsPendingStartup stats then 1 else 0)
    + bsInfoDepth stats + bsStatusDepth stats + bsSystemDepth stats + bsQueryLogDepth stats

formatDuration :: NominalDiffTime -> Text
formatDuration = T.pack . show

formatDelay :: Int -> Text
formatDelay us = T.pack (show (fromIntegral us / (1_000_000 :: Double))) <> "s"

formatStats :: BufferStats -> Text
formatStats stats =
  "{startup=" <> (if bsPendingStartup stats then "pending" else "none")
    <> ", info=" <> intTxt (bsInfoDepth stats)
    <> ", status=" <> intTxt (bsStatusDepth stats)
    <> ", system=" <> intTxt (bsSystemDepth stats)
    <> ", query_logs=" <> intTxt (bsQueryLogDepth stats)
    <> "}"
  where
    intTxt = T.pack . show
