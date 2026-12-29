-- | Test the 'replay' subcommand's option parsing and its query-log replay behaviour.

module TestReplay
     ( tests
     ) where

import           Control.Monad                               ( foldM, void )

import           Data.Aeson                                  ( Value (..), object, toJSON, (.=) )
import qualified Data.Aeson.Key                              as Key
import qualified Data.Aeson.KeyMap                           as KeyMap
import           Data.Time

import           Database.PostgreSQL.Simple                  ( execute_ )

import           Effectful

import           GHC.Exts                                    ( fromString )

import           Haskbike.API.ResponseWrapper                ( ResponseWrapper (..) )
import qualified Haskbike.API.StationStatus                  as AST
import           Haskbike.API.Utils                          ( StationStatusSimple (..), baseStatus,
                                                               stationStatusFromSimple )
import           Haskbike.CLI.Options                        ( Command (..), ReplayOptions (..), commandParser )
import           Haskbike.CLI.Replay                         ( ReplaySummary (..), replayBatch, replayQueryLog )
import           Haskbike.Database.BikeShare
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Operations                ( insertStationInformation, queryRowCount,
                                                               queryStationInformationByIds, queryStationStatusLatest )
import           Haskbike.Database.Operations.QueryLogs      ( insertQueryLog, queryReplayableQueryLogs )
import           Haskbike.Database.Tables.QueryLogs
import qualified Haskbike.Database.Tables.StationInformation as DBInfo
import qualified Haskbike.Database.Tables.StationStatus      as DBStatus
import           Haskbike.Database.Test.Utils
import           Haskbike.Effects.Database                   ( withDbConnection )

import           Options.Applicative

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "Replay option parsing tests"
  [ testCase "Replay options parse" replayOptionsParseWithFlags
  , testCase "Replay options parse defaults" replayOptionsParseWithDefaults
  , testCase "Replay options parse timestamp formats" replayOptionsParseTimestamps
  , testCase "Replay inserts a decodable failed query" replayInsertsDecodableFailedQuery
  , testCase "Replay leaves an undecodable body pending" replayLeavesUndecodableBodyPending
  , testCase "Replay dry run does not mark or insert" replayDryRunDoesNotMarkOrInsert
  , testCase "Replay batch pages past undecodable rows" replayBatchPagesAcrossCursor
  , testCase "Replay records a failing query and continues" replayRecordsFailingQueryAndContinues
  , testCase "Replay inserts missing-altitude station information" replayInsertsMissingAltitudeInformation
  , testCase "Replay inserts missing-charging station status using linked info" replayInsertsMissingChargingStatus
  ]

-- | Parsing @replay --endpoint station-status --limit 5 --dry-run@ yields the expected 'ReplayOptions'.
replayOptionsParseWithFlags :: IO ()
replayOptionsParseWithFlags =
  assertReplayOptionsParseTo ["replay", "--endpoint", "station-status", "--limit", "5", "--dry-run"] expectedOptions
  where
    expectedOptions = ReplayOptions { optReplayEndpoint = Just StationStatusEP
                                     , optReplaySince    = Nothing
                                     , optReplayUntil    = Nothing
                                     , optReplayLimit    = Just 5
                                     , optReplayId       = Nothing
                                     , optReplayDryRun   = True
                                     }

-- | Parsing @replay@ with no flags yields every 'Maybe' field unset and 'optReplayDryRun' clear.
replayOptionsParseWithDefaults :: IO ()
replayOptionsParseWithDefaults =
  assertReplayOptionsParseTo ["replay"] expectedOptions
  where
    expectedOptions = ReplayOptions { optReplayEndpoint = Nothing
                                     , optReplaySince    = Nothing
                                     , optReplayUntil    = Nothing
                                     , optReplayLimit    = Nothing
                                     , optReplayId       = Nothing
                                     , optReplayDryRun   = False
                                     }

-- | Parsing @--since@ and @--until@ accepts ISO-8601, space+UTC, bare UTC, and date-only formats.
replayOptionsParseTimestamps :: IO ()
replayOptionsParseTimestamps = do
  assertReplayOptionsParseTo ["replay", "--since", "2026-06-12T00:00:00Z", "--until", "2026-06-13 12:30:00 UTC"]
    expected { optReplaySince = Just t1, optReplayUntil = Just t2 }
  assertReplayOptionsParseTo ["replay", "--since", "2026-06-12 00:00:00", "--until", "2026-06-13"]
    expected { optReplaySince = Just t1, optReplayUntil = Just t3 }
  where
    t1 = UTCTime (fromGregorian 2026 6 12) 0
    t2 = UTCTime (fromGregorian 2026 6 13) (12 * 3600 + 30 * 60)
    t3 = UTCTime (fromGregorian 2026 6 13) 0
    expected = ReplayOptions { optReplayEndpoint = Nothing
                             , optReplaySince    = Nothing
                             , optReplayUntil    = Nothing
                             , optReplayLimit    = Nothing
                             , optReplayId       = Nothing
                             , optReplayDryRun   = False
                             }

-- | 'replayBatch' pages in bounded keyset chunks and advances past undecodable rows without looping.
replayBatchPagesAcrossCursor :: IO ()
replayBatchPagesAcrossCursor = withTempDbM Silent migrateDB $ do
  infoResponse <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  void $ insertQueryLog (QueryFailure t1 StationInformationEP "decode" (toJSON infoResponse))
  void $ insertQueryLog (QueryFailure t2 StationInformationEP "decode" (object ["nonsense" .= True]))
  void $ insertQueryLog (QueryFailure t3 StationInformationEP "decode" (toJSON infoResponse))

  let opts = ReplayOptions { optReplayEndpoint = Just StationInformationEP
                           , optReplaySince    = Nothing
                           , optReplayUntil    = Nothing
                           , optReplayLimit    = Nothing
                           , optReplayId       = Nothing
                           , optReplayDryRun   = True
                           }
  summary <- replayBatch 1 opts
  liftIO $ assertEqual "Considered all 3 rows across 3 pages" 3 (rsConsidered summary)
  liftIO $ assertEqual "2 decodable rows"                     2 (rsReplayed summary)
  liftIO $ assertEqual "1 undecodable row"                    1 (rsUndecodable summary)
  where
    t1 = UTCTime (fromGregorian 2026 6 1) 0
    t2 = UTCTime (fromGregorian 2026 6 2) 0
    t3 = UTCTime (fromGregorian 2026 6 3) 0

-- | Assert that parsing the given command-line arguments produces the 'Replay' command
-- carrying exactly the given 'ReplayOptions'.
assertReplayOptionsParseTo :: [String] -> ReplayOptions -> IO ()
assertReplayOptionsParseTo args expectedOptions =
  case execParserPure defaultPrefs (info commandParser mempty) args of
    Success (Replay parsedOptions) -> parsedOptions @?= expectedOptions
    Success _otherCommand          -> assertFailure "expected the 'Replay' command"
    Failure failure                -> assertFailure (fst (renderFailure failure "haskbike-cli"))
    CompletionInvoked _completion  -> assertFailure "expected a parse result, got a completion request"

expectSingle :: IOE :> es => [a] -> Eff es a
expectSingle [x] = pure x
expectSingle xs  = liftIO $ assertFailure ("Expected 1 pending query log, got " <> show (length xs))

-- | Replaying a failed query whose stored body decodes successfully inserts its rows, marks it
-- replayed, and is no longer returned by 'queryReplayableQueryLogs'.
replayInsertsDecodableFailedQuery :: IO ()
replayInsertsDecodableFailedQuery = withTempDbM Silent migrateDB $ do
  infoResponse <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  loggedTime   <- liftIO getCurrentTime
  void $ insertQueryLog (QueryFailure loggedTime StationInformationEP "decode" (toJSON infoResponse))

  queryLog <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing >>= expectSingle
  summary  <- replayQueryLog False queryLog
  liftIO $ assertEqual "Replayed the query log"        1 (rsReplayed summary)

  infoRowCount    <- queryRowCount bikeshareStationInformation
  liftIO $ assertBool "Inserted station information rows" (infoRowCount > 0)

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "No query logs left pending" 0 (length stillPending)

-- | Replaying a failed query whose stored body is valid JSON but not the endpoint's response shape
-- counts it as undecodable and leaves it pending (@replayed_at@ unset).
replayLeavesUndecodableBodyPending :: IO ()
replayLeavesUndecodableBodyPending = withTempDbM Silent migrateDB $ do
  loggedTime <- liftIO getCurrentTime
  void $ insertQueryLog (QueryFailure loggedTime StationInformationEP "decode" (object ["nonsense" .= True]))

  queryLog <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing >>= expectSingle
  summary  <- replayQueryLog False queryLog
  liftIO $ assertEqual "Counted as undecodable" 1 (rsUndecodable summary)

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "Query log is still pending" 1 (length stillPending)

-- | A dry run decodes and counts a decodable failed query as replayed, but inserts nothing and
-- leaves the query log pending.
replayDryRunDoesNotMarkOrInsert :: IO ()
replayDryRunDoesNotMarkOrInsert = withTempDbM Silent migrateDB $ do
  infoResponse <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  loggedTime   <- liftIO getCurrentTime
  void $ insertQueryLog (QueryFailure loggedTime StationInformationEP "decode" (toJSON infoResponse))

  queryLog <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing >>= expectSingle
  summary  <- replayQueryLog True queryLog
  liftIO $ assertEqual "Dry run counts as replayed" 1 (rsReplayed summary)

  infoRowCount <- queryRowCount bikeshareStationInformation
  liftIO $ assertEqual "Dry run does not insert" 0 infoRowCount

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "Dry run leaves the query log pending" 1 (length stillPending)

{- | A per-row insert failure (a CHECK constraint mimicking "no partition for this row") is caught,
counted, and leaves that query pending, without aborting the batch or poisoning the connection for
the next query: a second, healthy query replays normally afterward.
-}
replayRecordsFailingQueryAndContinues :: IO ()
replayRecordsFailingQueryAndContinues = withTempDbM Silent migrateDB $ do
  -- 1. Seed station_information for one station so station_status inserts can link.
  void $ insertStationInformation [(infoTime, manualStationInformation)]

  -- 2. Two decodable station_status bodies for that station: A (logged first) reports after the
  -- cutoff and will violate the CHECK constraint added below; B (logged second) reports before it
  -- and will insert cleanly.
  void $ insertQueryLog (QueryFailure loggedAtA StationStatusEP "decode" (toJSON (statusResponseAt failingTime)))
  void $ insertQueryLog (QueryFailure loggedAtB StationStatusEP "decode" (toJSON (statusResponseAt succeedingTime)))

  -- 3. Add a CHECK constraint mimicking a production "no partition for row" failure: any status
  -- reported at or after the cutoff violates it, so replaying query A's insert throws a 'SqlError'.
  void $ withDbConnection (\conn -> execute_ conn constraintSql)

  -- 4. Replay both pending queries, oldest logged first (A, then B).
  pendingBeforeReplay <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  summary <- foldM (\accumulated queryLog -> (accumulated <>) <$> replayQueryLog False queryLog) mempty pendingBeforeReplay

  -- 5. One failure (A), one success (B); A stays pending, B is inserted and marked replayed.
  liftIO $ assertEqual "One query failed the CHECK constraint (A)" 1 (rsFailed summary)
  liftIO $ assertEqual "One query replayed successfully (B)"       1 (rsReplayed summary)

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "Only the failing query (A) is still pending" [loggedAtA] (map _queryLogTime stillPending)

  statusRowCount <- queryRowCount bikeshareStationStatus
  liftIO $ assertEqual "Only B's status row was inserted" 1 statusRowCount

  where
    infoTime       = UTCTime (fromGregorian 2024 01 01) 0
    cutoffTime     = UTCTime (fromGregorian 2024 06 01) 0
    failingTime    = addUTCTime 3600    cutoffTime
    succeedingTime = addUTCTime (-3600) cutoffTime

    loggedAtA = UTCTime (fromGregorian 2025 01 01) 0
    loggedAtB = UTCTime (fromGregorian 2025 01 02) 0

    constraintSql =
      fromString ("ALTER TABLE station_status ADD CONSTRAINT replay_test_window CHECK (last_reported < '" <> show cutoffTime <> "')")

    statusResponseAt lastReported = ResponseWrapper
      { _respLastUpdated = lastReported
      , _respTtl         = 30
      , _respVer         = "2.3"
      , _respData        = [stationStatusFromSimple baseStatus (StationStatusSimple 7001 lastReported 10 0 0 10 0 0 0 0)]
      }

deleteStationKey :: String -> Value -> Value
deleteStationKey key (Object top) =
  case KeyMap.lookup "data" top of
    Just (Object dat) ->
      case KeyMap.lookup "stations" dat of
        Just (Array stations) ->
          let stations' = fmap deleteFromObject stations
              dat'      = KeyMap.insert "stations" (Array stations') dat
          in Object (KeyMap.insert "data" (Object dat') top)
        _ -> Object top
    _ -> Object top
  where
    deleteFromObject (Object o) = Object (KeyMap.delete (Key.fromString key) o)
    deleteFromObject v          = v
deleteStationKey _ v = v

replayInsertsMissingAltitudeInformation :: IO ()
replayInsertsMissingAltitudeInformation = withTempDbM Silent migrateDB $ do
  let infoTime   = UTCTime (fromGregorian 2025 12 16) (timeOfDayToTime midday)
      loggedTime = addUTCTime 60 infoTime
      infoResponse = ResponseWrapper
        { _respLastUpdated = infoTime
        , _respTtl         = 30
        , _respVer         = "2.3"
        , _respData        = [manualStationInformation]
        }
      payload = deleteStationKey "altitude" (toJSON infoResponse)
  void $ insertQueryLog (QueryFailure loggedTime StationInformationEP "decode" payload)

  queryLog <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing >>= expectSingle
  summary  <- replayQueryLog False queryLog
  liftIO $ do
    assertEqual "Replayed the missing-altitude query" 1 (rsReplayed summary)
    assertEqual "Inserted one station information row" 1 (rsRows summary)

  infoRows <- queryStationInformationByIds [7001]
  liftIO $ case infoRows of
    [row] -> assertEqual "Omitted altitude stored as Nothing" Nothing (DBInfo._infoAltitude row)
    other -> assertFailure ("Expected 1 info row, got " ++ show (length other))

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "Missing-altitude query log marked replayed" 0 (length stillPending)

replayInsertsMissingChargingStatus :: IO ()
replayInsertsMissingChargingStatus = withTempDbM Silent migrateDB $ do
  let infoTime        = UTCTime (fromGregorian 2025 12 16) (timeOfDayToTime midday)
      statusTime      = addUTCTime 3600 infoTime
      loggedInfoTime  = addUTCTime 60 infoTime
      loggedStatusTime = addUTCTime 3660 infoTime
      infoResponse = ResponseWrapper
        { _respLastUpdated = infoTime
        , _respTtl         = 30
        , _respVer         = "2.3"
        , _respData        = [manualStationInformation]
        }
      status = stationStatusFromSimple baseStatus
                 (StationStatusSimple 7001 statusTime 10 0 0 10 0 0 0 0)
      statusResponse = ResponseWrapper
        { _respLastUpdated = statusTime
        , _respTtl         = 30
        , _respVer         = "2.3"
        , _respData        = [status]
        }
      infoPayload   = deleteStationKey "altitude" (toJSON infoResponse)
      statusPayload = deleteStationKey "is_charging_station" (toJSON statusResponse)
  void $ insertQueryLog (QueryFailure loggedInfoTime StationInformationEP "decode" infoPayload)
  void $ insertQueryLog (QueryFailure loggedStatusTime StationStatusEP "decode" statusPayload)

  pending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  summary <- foldM (\acc queryLog -> (acc <>) <$> replayQueryLog False queryLog) mempty pending
  liftIO $ do
    assertEqual "Replayed info and status queries" 2 (rsReplayed summary)
    assertEqual "Inserted one info row and one status row" 2 (rsRows summary)

  mStatus <- queryStationStatusLatest 7001
  liftIO $ case mStatus of
    Nothing -> assertFailure "Expected replayed status row"
    Just row -> do
      assertEqual "Charging fallback equals linked info value" True
        (DBStatus._statusIsChargingStation (DBStatus._statusCommon row))
      assertEqual "fromBeamStationStatusToJSON exposes Just True"
        (Just True) (AST._statusIsChargingStation (DBStatus.fromBeamStationStatusToJSON row))

  stillPending <- queryReplayableQueryLogs Nothing Nothing Nothing Nothing Nothing
  liftIO $ assertEqual "Info and status query logs marked replayed" 0 (length stillPending)
