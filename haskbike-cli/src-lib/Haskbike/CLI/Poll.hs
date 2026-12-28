-- | Poll the API for status updates, queueing results for the database writer.
module Haskbike.CLI.Poll
     ( EndpointSpec (..)
     , PollStepOutcome (..)
     , PolledEndpoint (..)
     , dispatchPoll
     , pollClient
     , pollClientWithPolicy
     , pollEndpoint
     , pollEndpointOnce
     , polledEndpoints
     , stationInfoSpec
     , stationStatusSpec
     , systemInfoSpec
     ) where

import           Control.Concurrent                 ( threadDelay )
import           Control.Monad                      ( void )

import qualified Data.Text                          as T
import           Data.Time                          ( getCurrentTime )
import           Data.Time.Extras                   ( utcToPosix )

import           Effectful
import           Effectful.Concurrent.Async         ( Async, Concurrent, wait, waitAnyCatchSTM, withAsync )
import           Effectful.Concurrent.STM           ( STM, atomically, orElse, retry )

import qualified Haskbike.API.Client                as C
import           Haskbike.API.ClientLifted          ( runQueryM )
import           Haskbike.API.ResponseWrapper       ( ResponseWrapper (..) )
import qualified Haskbike.API.StationInformation    as AT
import qualified Haskbike.API.StationStatus         as AT
import qualified Haskbike.API.SystemInformation     as AT
import           Haskbike.CLI.Options               ( PollOptions (..) )
import           Haskbike.CLI.Poll.Utils            ( ResponseValid (..), logBraces, mkQueryFailure, processWrapper )
import           Haskbike.CLI.Poll.Writer
import           Haskbike.Database.EndpointQueried  ( EndpointQueried (..) )
import           Haskbike.Database.Tables.QueryLogs ( QueryResult (..) )
import           Haskbike.Effects.Database          ( Database )
import           Haskbike.Effects.GbfsClient        ( GbfsClient )
import           Haskbike.Effects.Log               ( Log, logError, logException, logInfo )

import           Prelude                            hiding ( log )

import           Servant.Client                     ( ClientM )

import           UnliftIO                           ( catch, throwIO, timeout )


-- | Specification of a polled endpoint and how its responses map into the write buffer.
data EndpointSpec a = EndpointSpec
  { esEndpoint    :: EndpointQueried
  , esFetch       :: ClientM (ResponseWrapper a)
  , esToWriteItem :: ResponseWrapper a -> WriteItem
  }

-- | Existential wrapper so all polled endpoints can share one list.
data PolledEndpoint where
  PolledEndpoint :: EndpointSpec a -> PolledEndpoint

-- | Outcome of a single poll attempt; carries the recommended sleep in seconds.
data PollStepOutcome
  = StepEnqueued !Int
  | StepStale !Int
  | StepClientError !Int
  deriving (Eq, Show)

stationInfoSpec :: EndpointSpec [AT.StationInformation]
stationInfoSpec = EndpointSpec
  { esEndpoint    = StationInformationEP
  , esFetch       = C.stationInformation
  , esToWriteItem = WriteStationInformation
  }

stationStatusSpec :: EndpointSpec [AT.StationStatus]
stationStatusSpec = EndpointSpec
  { esEndpoint    = StationStatusEP
  , esFetch       = C.stationStatus
  , esToWriteItem = WriteStationStatus
  }

systemInfoSpec :: EndpointSpec AT.SystemInformation
systemInfoSpec = EndpointSpec
  { esEndpoint    = SystemInformationEP
  , esFetch       = C.systemInformation
  , esToWriteItem = WriteSystemInformation
  }

polledEndpoints :: [PolledEndpoint]
polledEndpoints =
  [ PolledEndpoint stationInfoSpec
  , PolledEndpoint stationStatusSpec
  , PolledEndpoint systemInfoSpec
  ]


-- | Dispatch CLI arguments to the poller.
dispatchPoll :: (Database :> es, GbfsClient :> es, Log :> es, Concurrent :> es, IOE :> es)
             => PollOptions
             -> Eff es ()
dispatchPoll opts = pollClient opts `catch` handlePollException

-- | Handle a polling exception.
handlePollException :: (Log :> es, IOE :> es)
                    => PollException
                    -> Eff es ()
handlePollException e = logError ("Poll exception: " <> T.pack (show e)) >> liftIO (throwIO e)

-- | Poll all endpoints using the default buffer policy.
pollClient :: (Database :> es, GbfsClient :> es, Log :> es, Concurrent :> es, IOE :> es)
           => PollOptions -> Eff es ()
pollClient pollOptions =
  pollClientWithPolicy defaultBufferPolicy pollOptions retry

-- | Poll all endpoints until the shutdown signal fires or a worker fails.
pollClientWithPolicy :: (Database :> es, GbfsClient :> es, Log :> es, Concurrent :> es, IOE :> es)
                     => BufferPolicy
                     -> PollOptions
                     -> STM ()
                     -> Eff es ()
pollClientWithPolicy policy pollOptions shutdownSignal = do
  buf <- newWriteBuffer policy (optPollPopulateStatusChanges pollOptions)
  logInfo "Initializing insertion and polling threads."
  withAsync (runWriteBuffer buf) $ \writerAsync -> do
    outcome <- withPollers buf polledEndpoints $ \pollerAsyncs ->
      atomically $
        (Left () <$ shutdownSignal)
          `orElse`
        (Right <$> waitAnyCatchSTM (writerAsync : pollerAsyncs))
    case outcome of
      Left () -> do
        closeWriteBuffer buf DrainWhileAvailable
        void $ timeout (bpShutdownDrainMicros policy) (wait writerAsync)
        logInfo "Polling and insertion threads terminated."
      Right (_, result) -> case result of
        Left ex  -> liftIO $ throwIO ex
        Right () -> pure ()

withPollers :: (GbfsClient :> es, Log :> es, Concurrent :> es, IOE :> es)
            => WriteBuffer
            -> [PolledEndpoint]
            -> ([Async ()] -> Eff es a)
            -> Eff es a
withPollers _   [] action = action []
withPollers buf (PolledEndpoint spec : rest) action =
  withAsync (pollEndpoint buf spec) $ \pollerAsync ->
    withPollers buf rest (\restAsyncs -> action (pollerAsync : restAsyncs))

-- | Poll a single endpoint once, enqueueing its response or query log without sleeping.
pollEndpointOnce :: (GbfsClient :> es, Log :> es, IOE :> es)
                 => WriteBuffer
                 -> EndpointSpec a
                 -> Int
                 -> Eff es (PollStepOutcome, Int)
pollEndpointOnce buf spec lastUpdated = do
  resp <- runQueryM (esFetch spec)
  case resp of
    Left clientErr -> do
      now <- liftIO getCurrentTime
      logException clientErr
      enqueueWrite buf (WriteQueryLog (mkQueryFailure now (esEndpoint spec) clientErr))
      pure (StepClientError 10, lastUpdated)
    Right wrapper ->
      processWrapper (esEndpoint spec) wrapper lastUpdated >>= \case
        StaleResponse delay -> do
          enqueueWrite buf (WriteQueryLog (QuerySuccess (_respLastUpdated wrapper) (esEndpoint spec)))
          pure (StepStale (max 1 delay), lastUpdated)
        ValidResponse valid -> do
          enqueueWrite buf (esToWriteItem spec valid)
          let epName = T.pack (show (esEndpoint spec))
              ttlTxt = T.pack (show (_respTtl valid)) <> "s"
          logInfo $ logBraces epName <> " Queued records for insertion - sleeping for " <> ttlTxt
          pure ( StepEnqueued (_respTtl valid)
               , utcToPosix (_respLastUpdated valid) + _respTtl valid
               )

-- | Poll a single endpoint forever, sleeping for the outcome's recommended delay.
pollEndpoint :: (GbfsClient :> es, Log :> es, IOE :> es)
             => WriteBuffer -> EndpointSpec a -> Eff es ()
pollEndpoint buf spec = loop 0
  where
    loop lastUpdated = do
      (outcome, nextLastUpdated) <- pollEndpointOnce buf spec lastUpdated
      liftIO $ delaySecs (stepDelay outcome)
      loop nextLastUpdated

stepDelay :: PollStepOutcome -> Int
stepDelay = \case
  StepEnqueued secs   -> max 0 secs
  StepStale secs      -> max 0 secs
  StepClientError secs -> max 0 secs

delaySecs :: Int -> IO ()
delaySecs secs = threadDelay (secs * 1_000_000)
