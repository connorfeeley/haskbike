{-# LANGUAGE DataKinds #-}
-- | Test the client functions.

module TestPoll
     ( tests
     ) where

import           Control.Concurrent                 ( threadDelay )
import           Control.Concurrent.STM             ( atomically, check, newTVarIO, readTVar, writeTVar )
import qualified Control.Exception                  as E
import           Control.Monad                      ( guard, void )

import           Data.Aeson                         ( Value (Null), object, (.=) )
import           Data.Int                           ( Int64 )
import           Data.IORef                         ( IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef,
                                                      writeIORef )
import           Data.List                          ( intercalate )
import           Data.Maybe                         ( isJust, mapMaybe )
import           Data.Pool                          ( Pool )
import           Data.String                        ( fromString )
import qualified Data.Text                          as T
import           Data.Time                          ( UTCTime (..), addUTCTime, diffUTCTime, fromGregorian,
                                                      getCurrentTime )
import           Data.Time.Format                   ( defaultTimeLocale, formatTime )

import           Database.PostgreSQL.Simple         ( ConnectInfo (..), Connection, ExecStatus (..), Only (..),
                                                      SqlError (..), query )

import           Effectful
import           Effectful.Concurrent.Async         ( Concurrent, async, concurrently, runConcurrent, wait )
import           Effectful.Dispatch.Dynamic         ( interpret )

import           Haskbike.API.BikeShare             ( bikeshareBaseUrl )
import           Haskbike.API.MockServer            ( MockServerLog (MockServerLogNever), mockServerBaseUrl,
                                                      runMockServer )
import           Haskbike.API.ResponseWrapper       ( ResponseWrapper (..) )
import qualified Haskbike.API.SystemInformation     as AT
import           Haskbike.CLI.Options               ( PollOptions (..), PopulateStatusChangesOpt (..) )
import           Haskbike.CLI.Poll
import           Haskbike.CLI.Poll.Utils            ( mkQueryFailure )
import           Haskbike.CLI.Poll.Writer
import           Haskbike.Database.BikeShare        ( bikeshareQueryLog, bikeshareStationInformation,
                                                      bikeshareStationStatus, bikeshareSystemInformation, migrateDB )
import           Haskbike.Database.Connection       ( mkDatabaseConnectionPool )
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Error            ( PermanentReason (..) )
import           Haskbike.Database.Operations       ( lockTableAndSleep, queryRowCount )
import           Haskbike.Database.Tables.QueryLogs ( QueryResult (..) )
import           Haskbike.Database.Test.Utils
import           Haskbike.Effects.Database          ( Database (..), runDatabase, withDbConnection )
import           Haskbike.Effects.GbfsClient        ( GbfsClient (..), runGbfsClient )
import           Haskbike.Effects.Log               ( Log (..), LogAction (..), Message, Msg (..), logInfo, logWarning,
                                                      runLogColog, runLogSilent )

import           Network.HTTP.Client                ( newManager )
import           Network.HTTP.Client.TLS            ( tlsManagerSettings )
import           Network.HTTP.Types                 ( http11, status200 )

import           Prelude                            hiding ( log )

import           Servant.Client                     ( BaseUrl (..), ClientError (..) )
import           Servant.Client.Core.Response       ( ResponseF (..) )

import           System.Directory                   ( createDirectoryIfMissing, getTemporaryDirectory,
                                                      removeDirectoryRecursive )
import           System.Exit                        ( ExitCode (..) )
import           System.Process                     ( readProcessWithExitCode )
import qualified System.Timeout                     as ST

import           Test.Tasty
import           Test.Tasty.HUnit

import           UnliftIO                           ( timeout )
import qualified UnliftIO.Async                     as UA

import           Unsafe.Coerce                      ( unsafeCoerce )


tests :: TestTree
tests = testGroup "Polling tests"
  [ testCase "Poll API"      pollApi
  , testCase "Poll mock API" pollMock
  , testCase "Queued records inserted after table lock released" pollMockAndTestQueueing
  , testCase "Outage state machine" unit_outageStateMachine
  , testCase "Startup AutoPopulate drains first across transient errors" unit_startupDrainsFirst
  , testCase "Transient failure preserves in-flight item and retries idempotently" unit_transientRetryPreservesItem
  , testCase "Chronological merge drains station information before station status" unit_chronologicalMergeOrder
  , testCase "StaleResponse query success log is persisted on first attempt" unit_staleQueryLogFirstAttempt
  , testCase "Permanent database failure aborts polling" unit_permanentDbFailureAborts
  , testCase "Query log overflow drops oldest without full queue" unit_queryLogOverflowDropsOldest
  , testCase "Entity lane throws FullQueue at capacity" unit_entityLaneFullQueue
  , testCase "DrainWhileAvailable wakes immediately from long backoff" unit_drainWhileAvailableWakesFromLongBackoff
  , testCase "pollEndpointOnce records client error without crashing" unit_pollEndpointOnceClientError
  , testCase "mkQueryFailure preserves replay error_json invariant" unit_mkQueryFailure
  , testCase "Database restart while polling preserves all queued requests" databaseRestartWhilePolling
  ]


-- | Test polling the PBSC API.
pollApi :: IO ()
pollApi = withTempDbM Silent migrateDB $ do
  clientManager <- liftIO $ newManager tlsManagerSettings
  runConcurrent . runGbfsClient clientManager bikeshareBaseUrl $
    void $ timeout (5 * 1000000) (pollClient (PollOptions NeverPopulate))

-- | Test polling the mock API.
pollMock :: IO ()
pollMock = withTempDbM Silent migrateDB $ do
  clientManager <- liftIO $ newManager tlsManagerSettings
  runConcurrent . runGbfsClient clientManager mockServerBaseUrl $
    void $ timeout (5 * 1000000) (pollClient (PollOptions NeverPopulate))

{- | Poll mock info API and queue records for insertion, but lock info table.
Checks that queued records are all inserted after table is unlocked.
-}
pollMockAndTestQueueing :: IO ()
pollMockAndTestQueueing = withTempDbM Silent migrateDB $ do
  clientManager <- liftIO $ newManager tlsManagerSettings
  runConcurrent . runGbfsClient clientManager mockServerBaseUrl $
    void (concurrently (timeout (10 * 1000000) (runMockServer MockServerLogNever 8082))
                       (concurrently (lockInfoTable 5)
                                     pollInfoOnly
                       )
         )

lockInfoTable :: (Database :> es, Log :> es)
              => Int -> Eff es ()
lockInfoTable duration = do
  logWarning . T.pack $ "Locking " <> tableName <> " for " <> show duration <> " seconds."
  lockTableAndSleep tableName duration
  where tableName = "station_information"

pollInfoOnly :: (Database :> es, GbfsClient :> es, Log :> es, Concurrent :> es, IOE :> es) => Eff es ()
pollInfoOnly = do
  logInfo "Initializing insertion and polling threads."
  buf <- newWriteBuffer defaultBufferPolicy NeverPopulate
  writerAsync <- async (runWriteBuffer buf)
  let pollLoop lastUpdated remaining
        | remaining <= 0 = pure lastUpdated
        | otherwise = do
            (outcome, nextLastUpdated) <- pollEndpointOnce buf stationInfoSpec lastUpdated
            liftIO $ threadDelay (stepDelayForTest outcome * 1000000)
            pollLoop nextLastUpdated (remaining - 1 :: Int)
  _ <- pollLoop 0 iterations
  closeWriteBuffer buf DrainAll
  wait writerAsync
  logInfo "Polling done."

  infoRowCount <- queryRowCount bikeshareStationInformation
  queriesRowCount <- queryRowCount bikeshareQueryLog
  liftIO $ do
    assertEqual "Inserted all blocked station information." (iterations * 1000) infoRowCount
    assertEqual "Inserted query log for every polled response." iterations queriesRowCount
  where
    iterations = 5

    stepDelayForTest (StepEnqueued secs)    = secs
    stepDelayForTest (StepStale secs)       = secs
    stepDelayForTest (StepClientError secs) = secs


unit_outageStateMachine :: IO ()
unit_outageStateMachine = do
  let policy = defaultBufferPolicy
      t0 = UTCTime (fromGregorian 2026 1 1) 0
      t1 = addUTCTime 1 t0
      t61 = addUTCTime 61 t0
  assertEqual "backoff doubles" 2_000_000 (nextBackoffMicros policy 1_000_000)
  assertEqual "backoff caps at max" 30_000_000 (nextBackoffMicros policy 20_000_000)
  assertEqual "backoff saturates without overflow" 30_000_000 (nextBackoffMicros policy maxBound)

  let (s1, d1, w1) = recordFailure policy t0 DbHealthy
  assertEqual "initial delay" 1_000_000 d1
  assertBool "entering outage logs" w1
  assertEqual "state after first failure"
    (DbUnavailable { ouSince = t0, ouLastLoggedAt = t0, ouAttempts = 1, ouNextDelayUs = 2_000_000 })
    s1

  let (s2, d2, w2) = recordFailure policy t1 s1
  assertEqual "second failure sleeps next delay" 2_000_000 d2
  assertBool "no warning before interval" (not w2)
  assertEqual "attempts increment" 2 (ouAttempts s2)
  assertEqual "next delay advanced" 4_000_000 (ouNextDelayUs s2)
  assertEqual "last logged unchanged" t0 (ouLastLoggedAt s2)

  let (s3, d3, w3) = recordFailure policy t61 s2
  assertEqual "third failure sleeps current next delay" 4_000_000 d3
  assertBool "warning after log interval" w3
  assertEqual "last logged advanced" t61 (ouLastLoggedAt s3)
  assertEqual "attempts increment to 3" 3 (ouAttempts s3)
  assertEqual "next delay doubles to 8s" 8_000_000 (ouNextDelayUs s3)

  let (_, _, w4) = recordFailure policy (addUTCTime 1 t61) s3
  assertBool "warning suppressed within interval" (not w4)

  assertEqual "healthy success has no summary" (DbHealthy, Nothing) (recordSuccess t0 DbHealthy)
  let (sAfter, mSummary) = recordSuccess t61 s3
  assertEqual "healthy after success" DbHealthy sAfter
  assertEqual "outage summary captures duration and attempts"
    (Just OutageSummary { osDuration = diffUTCTime t61 t0, osAttempts = 3 })
    mSummary

  let maxed = foldl (\st _ -> let (st', _, _) = recordFailure policy t61 st in st') s1 [1 .. 10 :: Int]
  assertEqual "backoff progression is capped" (bpMaxBackoffMicros policy) (ouNextDelayUs maxed)

unit_startupDrainsFirst :: IO ()
unit_startupDrainsFirst = do
  let policy = defaultBufferPolicy
        { bpInitialBackoffMicros = 1_000
        , bpMaxBackoffMicros      = 5_000
        }
      ioe = E.toException (userError "connection reset")
      shutdown = E.toException (SqlError "57P03" FatalError "database system is starting up" "" "")
      t0 = UTCTime (fromGregorian 2026 1 1) 0
  buf <- runEff $ newWriteBuffer policy AutoPopulate
  initialStats <- runEff $ readBufferStats buf
  assertBool "startup work is pending" (bsPendingStartup initialStats)
  runEff . runLogSilent $ enqueueWrite buf (WriteStationInformation (mkResponse t0 []))
  runEff $ closeWriteBuffer buf DrainAll

  logsRef <- newLogRef
  stub <- newStubDb [StubFail ioe, StubFail shutdown, StubOk 7, StubOk 8]
  runStubbed stub logsRef (runWriteBuffer buf)

  calls <- readStubCalls stub
  case calls of
    [Left _, Left _, Right 7, Right 8] -> pure ()
    _                                  -> assertFailure ("unexpected stub calls: " <> show calls)
  logs <- readLogLines logsRef
  assertEqual "startup drains before queued entity" ["Startup", "Station Information"] (insertLogTags logs)
  finalStats <- runEff $ readBufferStats buf
  assertBool "startup cleared" (not (bsPendingStartup finalStats))
  assertEqual "info drained" 0 (bsInfoDepth finalStats)

unit_transientRetryPreservesItem :: IO ()
unit_transientRetryPreservesItem = do
  let policy = defaultBufferPolicy
        { bpInitialBackoffMicros = 200_000
        , bpMaxBackoffMicros      = 200_000
        }
      transient = E.toException (SqlError "57P03" FatalError "database system is starting up" "" "")
      t0 = UTCTime (fromGregorian 2026 1 1) 0
  buf <- runEff $ newWriteBuffer policy NeverPopulate
  runEff . runLogSilent $ enqueueWrite buf (WriteStationStatus (mkResponse t0 []))
  logsRef <- newLogRef
  stub <- newStubDb [StubFail transient, StubOk 5]
  runStubbedConcurrent stub logsRef $ do
    writerAsync <- async (runWriteBuffer buf)
    liftIO $ void $ waitUntilIO "first failed transaction" (\calls -> length calls >= 1) (readStubCalls stub)
    stats <- readBufferStats buf
    liftIO $ assertEqual "in-flight item remains queued during backoff" 1 (bsStatusDepth stats)
    closeWriteBuffer buf DrainAll
    wait writerAsync

  calls <- readStubCalls stub
  case calls of
    [Left _, Right 5] -> pure ()
    _                 -> assertFailure ("expected one failure then success, got " <> show calls)
  logs <- readLogLines logsRef
  assertBool "retry uses idempotent write path" (any (T.isInfixOf "idempotent") logs)
  finalStats <- runEff $ readBufferStats buf
  assertEqual "item committed after retry" 0 (bsStatusDepth finalStats)

unit_chronologicalMergeOrder :: IO ()
unit_chronologicalMergeOrder = do
  let t0 = UTCTime (fromGregorian 2026 1 1) 0
      tEarlier = addUTCTime (-10) t0
  tieBuf <- runEff $ newWriteBuffer defaultBufferPolicy NeverPopulate
  runEff . runLogSilent $ do
    enqueueWrite tieBuf (WriteStationStatus (mkResponse t0 []))
    enqueueWrite tieBuf (WriteStationInformation (mkResponse t0 []))
    enqueueWrite tieBuf (WriteSystemInformation (mkResponse t0 dummySystemInfo))
    enqueueWrite tieBuf (WriteQueryLog (QuerySuccess t0 VersionsEP))
  runEff $ closeWriteBuffer tieBuf DrainAll
  tieLogsRef <- newLogRef
  tieStub <- newStubDb (replicate 4 (StubOk 1))
  runStubbed tieStub tieLogsRef (runWriteBuffer tieBuf)
  tieLogs <- readLogLines tieLogsRef
  assertEqual "equal-timestamp lane tie-break"
    ["Station Information", "System Information", "Station Status", "Versions"]
    (insertLogTags tieLogs)

  timeBuf <- runEff $ newWriteBuffer defaultBufferPolicy NeverPopulate
  runEff . runLogSilent $ do
    enqueueWrite timeBuf (WriteStationInformation (mkResponse t0 []))
    enqueueWrite timeBuf (WriteStationStatus (mkResponse tEarlier []))
  runEff $ closeWriteBuffer timeBuf DrainAll
  timeLogsRef <- newLogRef
  timeStub <- newStubDb (replicate 2 (StubOk 1))
  runStubbed timeStub timeLogsRef (runWriteBuffer timeBuf)
  timeLogs <- readLogLines timeLogsRef
  assertEqual "earlier timestamp drains before another lane"
    ["Station Status", "Station Information"]
    (insertLogTags timeLogs)

unit_staleQueryLogFirstAttempt :: IO ()
unit_staleQueryLogFirstAttempt = do
  let t0 = UTCTime (fromGregorian 2026 1 1) 0
  buf <- runEff $ newWriteBuffer defaultBufferPolicy NeverPopulate
  runEff . runLogSilent $ enqueueWrite buf (WriteQueryLog (QuerySuccess t0 StationInformationEP))
  runEff $ closeWriteBuffer buf DrainAll
  logsRef <- newLogRef
  stub <- newStubDb [StubOk 1]
  runStubbed stub logsRef (runWriteBuffer buf)
  calls <- readStubCalls stub
  case calls of
    [Right 1] -> pure ()
    _         -> assertFailure ("stale query log should insert on first attempt, got " <> show calls)
  logs <- readLogLines logsRef
  assertEqual "query log stamped for Station Information" ["Station Information"] (insertLogTags logs)
  assertBool "no idempotent retry log on first attempt" (not (any (T.isInfixOf "idempotent") logs))

unit_permanentDbFailureAborts :: IO ()
unit_permanentDbFailureAborts = do
  let t0 = UTCTime (fromGregorian 2026 1 1) 0
      bad = SqlError "42P01" FatalError "relation \"queries\" does not exist" "" ""
  buf <- runEff $ newWriteBuffer defaultBufferPolicy NeverPopulate
  runEff . runLogSilent $ enqueueWrite buf (WriteQueryLog (QuerySuccess t0 StationInformationEP))
  stub <- newStubDb [StubFail (E.toException bad)]
  result <- E.try @E.SomeException $
    runEff . runLogSilent . runStubDatabase stub $ runWriteBuffer buf
  case result of
    Left ex -> case E.fromException ex :: Maybe PollException of
      Just (PermanentDbFailure _ (SqlStateError "42P01" _)) -> pure ()
      other -> assertFailure ("expected PermanentDbFailure SqlStateError 42P01, got " <> show other)
    Right () -> assertFailure "expected a permanent database failure"
  calls <- readStubCalls stub
  assertEqual "stopped after one attempt" 1 (length calls)
  stats <- runEff $ readBufferStats buf
  assertEqual "item not dropped on permanent failure" 1 (bsQueryLogDepth stats)

unit_queryLogOverflowDropsOldest :: IO ()
unit_queryLogOverflowDropsOldest = do
  let policy = defaultBufferPolicy { bpQueryLogCapacity = 3 }
      times =
        [ UTCTime (fromGregorian 2020 1 1) 0
        , UTCTime (fromGregorian 2021 1 1) 0
        , UTCTime (fromGregorian 2022 1 1) 0
        , UTCTime (fromGregorian 2023 1 1) 0
        , UTCTime (fromGregorian 2024 1 1) 0
        ]
  buf <- runEff $ newWriteBuffer policy NeverPopulate
  logsRef <- newLogRef
  runEff . runLogToRef logsRef $
    mapM_ (\t -> enqueueWrite buf (WriteQueryLog (QuerySuccess t VersionsEP))) times
  stats <- runEff $ readBufferStats buf
  assertEqual "query log lane capped" 3 (bsQueryLogDepth stats)
  runEff $ closeWriteBuffer buf DrainAll
  stub <- newStubDb (replicate 3 (StubOk 1))
  runStubbed stub logsRef (runWriteBuffer buf)
  calls <- readStubCalls stub
  assertEqual "drained remaining query logs" 3 (length calls)
  logs <- readLogLines logsRef
  assertBool "warned on query log overflow" (any (T.isInfixOf "dropped oldest") logs)

unit_entityLaneFullQueue :: IO ()
unit_entityLaneFullQueue = do
  let policy = defaultBufferPolicy { bpEndpointCapacity = 2 }
      t0 = UTCTime (fromGregorian 2026 1 1) 0
      item = WriteStationInformation (mkResponse t0 [])
  buf <- runEff $ newWriteBuffer policy NeverPopulate
  runEff . runLogSilent $ enqueueWrite buf item
  runEff . runLogSilent $ enqueueWrite buf item
  result <- E.try @E.SomeException $ runEff . runLogSilent $ enqueueWrite buf item
  case result of
    Left ex -> case E.fromException ex :: Maybe PollException of
      Just (FullQueue StationInformationEP) -> pure ()
      other -> assertFailure ("expected FullQueue StationInformationEP, got " <> show other)
    Right () -> assertFailure "expected FullQueue exception"
  stats <- runEff $ readBufferStats buf
  assertEqual "entity lane kept existing entries" 2 (bsInfoDepth stats)

unit_drainWhileAvailableWakesFromLongBackoff :: IO ()
unit_drainWhileAvailableWakesFromLongBackoff = do
  let policy = defaultBufferPolicy
        { bpInitialBackoffMicros = 30_000_000
        , bpMaxBackoffMicros      = 30_000_000
        }
      transient = E.toException (userError "connection reset")
      t0 = UTCTime (fromGregorian 2026 1 1) 0
  buf <- runEff $ newWriteBuffer policy NeverPopulate
  runEff . runLogSilent $ enqueueWrite buf (WriteStationInformation (mkResponse t0 []))
  logsRef <- newLogRef
  stub <- newStubDb [StubFail transient]
  runStubbedConcurrent stub logsRef $ do
    writerAsync <- async (runWriteBuffer buf)
    liftIO $ void $ waitUntilIO "first failed transaction" (\calls -> length calls >= 1) (readStubCalls stub)
    started <- liftIO getCurrentTime
    closeWriteBuffer buf DrainWhileAvailable
    mDone <- timeout 1_000_000 (wait writerAsync)
    ended <- liftIO getCurrentTime
    liftIO $ do
      assertBool "writer woke immediately from 30s backoff" (isJust mDone)
      assertBool "wake completed in under 1s" (diffUTCTime ended started < 1)
  calls <- readStubCalls stub
  assertEqual "no retry occurred after drain request" 1 (length calls)
  stats <- runEff $ readBufferStats buf
  assertEqual "abandoned item remains queued" 1 (bsInfoDepth stats)
  logs <- readLogLines logsRef
  assertBool "logged backlog abandonment" (any (T.isInfixOf "abandoning") logs)

unit_pollEndpointOnceClientError :: IO ()
unit_pollEndpointOnceClientError = do
  let clientErr = ConnectionError (E.toException (userError "connection refused"))
  buf <- runEff $ newWriteBuffer defaultBufferPolicy NeverPopulate
  logsRef <- newLogRef
  (outcome, nextUpdated) <-
    runEff . runLogToRef logsRef . runFailingGbfsClient clientErr $
      pollEndpointOnce buf stationInfoSpec 0
  assertEqual "client error returns 10s delay and keeps lastUpdated"
    (StepClientError 10, 0) (outcome, nextUpdated)
  stats <- runEff $ readBufferStats buf
  assertEqual "client error enqueued a query log" 1 (bsQueryLogDepth stats)
  logs <- readLogLines logsRef
  assertBool "client error logged" (any (T.isInfixOf "connection refused") logs)
  runEff $ closeWriteBuffer buf DrainAll
  stubLogsRef <- newLogRef
  stub <- newStubDb [StubOk 1]
  runStubbed stub stubLogsRef (runWriteBuffer buf)
  calls <- readStubCalls stub
  case calls of
    [Right 1] -> pure ()
    _         -> assertFailure ("queued failure log should drain, got " <> show calls)

unit_mkQueryFailure :: IO ()
unit_mkQueryFailure = do
  let t = UTCTime (fromGregorian 2026 1 2) 0
      connErr = ConnectionError (E.toException (userError "boom"))
  case mkQueryFailure t StationInformationEP connErr of
    QueryFailure t' ep' msg Null -> do
      assertEqual "time preserved" t t'
      assertEqual "endpoint preserved" StationInformationEP ep'
      assertBool "message describes connection error" ("Connection error" `T.isInfixOf` msg)
    other -> assertFailure ("unexpected QueryResult: " <> show other)
  let decodeErr body = DecodeFailure "decode failed" Response
        { responseStatusCode = status200
        , responseHeaders = mempty
        , responseHttpVersion = http11
        , responseBody = body
        }
  case mkQueryFailure t StationStatusEP (decodeErr "{\"replay\": true}") of
    QueryFailure _ _ _ jsonVal ->
      assertEqual "JSON decode failure preserves body for replay" (object ["replay" .= True]) jsonVal
    other -> assertFailure ("unexpected QueryResult: " <> show other)
  case mkQueryFailure t StationStatusEP (decodeErr "not json") of
    QueryFailure _ _ _ Null -> pure ()
    other                   -> assertFailure ("non-JSON body should store null error_json: " <> show other)


mkResponse :: UTCTime -> a -> ResponseWrapper a
mkResponse t payload = ResponseWrapper
  { _respLastUpdated = t
  , _respTtl         = 30
  , _respVer         = "2.3"
  , _respData        = payload
  }

dummySystemInfo :: AT.SystemInformation
dummySystemInfo = AT.SystemInformation
  { AT._sysInfStationCount         = 1
  , AT._sysInfVehicleCount         = AT.SystemInformationVehicleCount
      { AT.sysInfMechanicalCount = 1
      , AT.sysInfEbikeCount      = 1
      }
  , AT._sysInfBuildHash            = "hash"
  , AT._sysInfBuildLabel           = "label"
  , AT._sysInfBuildNumber          = "1"
  , AT._sysInfBuildVersion         = "1.0"
  , AT._sysInfLanguage             = "en"
  , AT._sysInfMobileHeadVersion    = 1
  , AT._sysInfMobileMinSuppVersion = 1
  , AT._sysInfName                 = "name"
  , AT._sysInfSysId                = "sys"
  , AT._sysInfTimeZone             = "UTC"
  }

data StubResponse
  = StubOk !Int
  | StubFail !E.SomeException

data StubDb = StubDb
  { stubScript :: IORef [StubResponse]
  , stubCalls  :: IORef [Either E.SomeException Int]
  }

newStubDb :: [StubResponse] -> IO StubDb
newStubDb script = StubDb <$> newIORef script <*> newIORef []

readStubCalls :: StubDb -> IO [Either E.SomeException Int]
readStubCalls stub = reverse <$> readIORef (stubCalls stub)

runStubDatabase :: IOE :> es => StubDb -> Eff (Database : es) a -> Eff es a
runStubDatabase stub = interpret $ \_ -> \case
  RunPg _ -> liftIO $ E.throwIO (userError "stub database: RunPg is not scripted")
  RunPgTransaction _ -> do
    -- persistWork only enters withPostgresTransaction to return an Int row count.
    response <- liftIO $ do
      script <- readIORef (stubScript stub)
      case script of
        []         -> pure (StubOk 0)
        (r : rest) -> writeIORef (stubScript stub) rest >> pure r
    case response of
      StubFail ex -> do
        liftIO $ modifyIORef' (stubCalls stub) (Left ex :)
        liftIO $ E.throwIO ex
      StubOk n -> do
        liftIO $ modifyIORef' (stubCalls stub) (Right n :)
        pure (unsafeCoerce n)
  WithConnection _ -> liftIO $ E.throwIO (userError "stub database: WithConnection is not scripted")

runFailingGbfsClient :: IOE :> es => ClientError -> Eff (GbfsClient : es) a -> Eff es a
runFailingGbfsClient err = interpret $ \_ -> \case
  RunGbfsQuery _ -> pure (Left err)

newLogRef :: IO (IORef [Message])
newLogRef = newIORef []

runLogToRef :: IOE :> es => IORef [Message] -> Eff (Log : es) a -> Eff es a
runLogToRef ref = runLogColog (LogAction $ \msg -> atomicModifyIORef' ref (\msgs -> (msg : msgs, ())))

readLogLines :: IORef [Message] -> IO [T.Text]
readLogLines ref = map msgText . reverse <$> readIORef ref

runStubbed :: StubDb -> IORef [Message] -> Eff '[Database, Log, IOE] a -> IO a
runStubbed stub logsRef action =
  runEff . runLogToRef logsRef . runStubDatabase stub $ action

runStubbedConcurrent :: StubDb -> IORef [Message] -> Eff '[Database, Log, Concurrent, IOE] a -> IO a
runStubbedConcurrent stub logsRef action =
  runEff . runConcurrent . runLogToRef logsRef . runStubDatabase stub $ action

insertLogTags :: [T.Text] -> [T.Text]
insertLogTags = mapMaybe $ \txt -> do
  rest <- T.stripPrefix "[" txt
  let (label, suffix) = T.breakOn " :: Insert]" rest
  guard (not (T.null suffix))
  pure label

waitUntilIO :: String -> (a -> Bool) -> IO a -> IO a
waitUntilIO label predicate action = go (200 :: Int)
  where
    go 0 = assertFailure ("Timed out waiting for: " <> label)
    go n = do
      value <- action
      if predicate value then pure value else threadDelay 10_000 >> go (n - 1)

waitUntilTimeout :: String -> (a -> Bool) -> IO a -> IO a
waitUntilTimeout label predicate action =
  ST.timeout (20 * 1_000_000) go >>= maybe (assertFailure ("Timed out waiting for: " <> label)) pure
  where
    go = do
      value <- action
      if predicate value then pure value else threadDelay 100_000 >> go


databaseRestartWhilePolling :: IO ()
databaseRestartWhilePolling = withTempPgCluster $ \dir connInfo -> do
  let logFile = dir <> "/postgres.log"
      mockPort = 8083
      baseUrl = mockServerBaseUrl { baseUrlPort = mockPort }
  pool <- mkDatabaseConnectionPool connInfo
  void $ runDb pool migrateDB
  clientManager <- newManager tlsManagerSettings
  UA.withAsync (runEff $ runMockServer MockServerLogNever mockPort) $ \_ -> do
    stopVar <- newTVarIO False
    logsRef <- newIORef []
    let shutdownSignal = do
          stop <- readTVar stopVar
          check stop
        policy = defaultBufferPolicy
          { bpInitialBackoffMicros = 100_000
          , bpMaxBackoffMicros      = 500_000
          , bpOutageLogIntervalSecs = 1
          }
        runPoller = runEff
          . runConcurrent
          . runLogToRef logsRef
          . runGbfsClient clientManager baseUrl
          . runDatabase False pool
          $ pollClientWithPolicy policy (PollOptions NeverPopulate) shutdownSignal
    UA.withAsync runPoller $ \pollerAsync -> do
      (infoBefore, statusBefore, sysBefore, queriesBefore) <-
        waitUntilTimeout "initial rows in all tables"
          (\(i, s, y, q) -> i > 0 && s > 0 && y > 0 && q > 0)
          (allTableCounts pool)
      outageStart <- getCurrentTime
      stopTempPg dir "fast"
      threadDelay (3 * 1_000_000)
      restartIssued <- getCurrentTime
      startTempPg dir logFile
      (infoAfter, statusAfter, sysAfter, queriesAfter) <-
        waitUntilTimeout "table counts to exceed pre-outage counts"
          (\(i, s, y, q) -> i > infoBefore && s > statusBefore && y > sysBefore && q > queriesBefore)
          (allTableCounts pool)
      assertBool "station_information count grew" (infoAfter > infoBefore)
      assertBool "station_status count grew" (statusAfter > statusBefore)
      assertBool "system_information count grew" (sysAfter > sysBefore)
      assertBool "queries count grew" (queriesAfter > queriesBefore)
      (winInfo, winStatus, winSys, winQueries) <-
        waitUntilTimeout "outage-window rows persisted across all tables"
          (\(i, s, y, q) -> i > 0 && s > 0 && y > 0 && q > 0)
          (windowCounts pool outageStart restartIssued)
      assertBool "station_information rows from outage window" (winInfo > 0)
      assertBool "station_status rows from outage window" (winStatus > 0)
      assertBool "system_information rows from outage window" (winSys > 0)
      assertBool "queries rows from outage window" (winQueries > 0)
      atomically $ writeTVar stopVar True
      UA.wait pollerAsync
      logs <- readLogLines logsRef
      let lowerLogs = map T.toLower logs
      assertBool "database outage was logged" (any (T.isInfixOf "outage") lowerLogs)
      assertBool "database recovery was logged" (any (T.isInfixOf "restored") lowerLogs)

withTempPgCluster :: (FilePath -> ConnectInfo -> IO a) -> IO a
withTempPgCluster action = do
  tmp <- getTemporaryDirectory
  now <- getCurrentTime
  let stamp = formatTime defaultTimeLocale "%s" now
      dir = tmp <> "/hb-pg-" <> stamp
      logFile = dir <> "/postgres.log"
  createDirectoryIfMissing True dir
  let cleanup = do
        _ <- E.try @E.SomeException $
          runProcessChecked "pg_ctl" ["-D", dir, "-m", "immediate", "stop"]
        _ <- E.try @E.SomeException $ removeDirectoryRecursive dir
        pure ()
      acquire = do
        runProcessChecked "initdb"
          ["-D", dir, "-U", pgTestUser, "-A", "trust", "--locale=C", "-E", "UTF8"]
        startTempPg dir logFile
        pure ConnectInfo
          { connectHost     = "127.0.0.1"
          , connectPort     = fromIntegral pgTestPort
          , connectUser     = pgTestUser
          , connectPassword = ""
          , connectDatabase = "postgres"
          }
  E.bracketOnError acquire (\_ -> cleanup) $ \connInfo ->
    action dir connInfo `E.finally` cleanup

pgTestPort :: Int
pgTestPort = 15439

pgTestUser :: String
pgTestUser = "haskbike_test"

pgServerOptions :: FilePath -> String
pgServerOptions dir = "-p " <> show pgTestPort <> " -h 127.0.0.1 -k " <> dir

startTempPg :: FilePath -> String -> IO ()
startTempPg dir logFile =
  runProcessChecked "pg_ctl"
    ["-D", dir, "-l", logFile, "-o", pgServerOptions dir, "-w", "start"]

stopTempPg :: FilePath -> String -> IO ()
stopTempPg dir mode =
  runProcessChecked "pg_ctl" ["-D", dir, "-m", mode, "-w", "stop"]

runProcessChecked :: FilePath -> [String] -> IO ()
runProcessChecked prog args = do
  (code, out, err) <- readProcessWithExitCode prog args ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> ioError . userError $
      prog <> " " <> intercalate " " args <> " failed (" <> show n <> "): " <> out <> err

runDb :: Pool Connection -> Eff '[Database, Log, IOE] a -> IO a
runDb pool action = runEff . runLogSilent . runDatabase False pool $ action

allTableCounts :: Pool Connection -> IO (Int, Int, Int, Int)
allTableCounts pool = do
  info <- runDb pool (queryRowCount bikeshareStationInformation)
  status <- runDb pool (queryRowCount bikeshareStationStatus)
  sys <- runDb pool (queryRowCount bikeshareSystemInformation)
  queries <- runDb pool (queryRowCount bikeshareQueryLog)
  pure (info, status, sys, queries)

windowCounts :: Pool Connection -> UTCTime -> UTCTime -> IO (Int, Int, Int, Int)
windowCounts pool start end = do
  info <- countRowsBetween pool "station_information" "reported" start end
  status <- countRowsBetween pool "station_status" "info_reported" start end
  sys <- countRowsBetween pool "system_information" "reported" start end
  queries <- countRowsBetween pool "queries" "time" start end
  pure (info, status, sys, queries)

countRowsBetween :: Pool Connection -> String -> String -> UTCTime -> UTCTime -> IO Int
countRowsBetween pool table column start end = do
  let startTxt = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q+00" start
      endTxt = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q+00" end
      sql = "SELECT count(*) FROM " <> table <> " WHERE " <> column
        <> " >= ?::timestamptz AND " <> column <> " < ?::timestamptz"
  rows <- runDb pool $ withDbConnection $ \conn ->
    query conn (fromString sql) (startTxt, endTxt) :: IO [Only Int64]
  case rows of
    [Only n] -> pure (fromIntegral n)
    _        -> assertFailure ("Expected one count row, got " <> show rows)
