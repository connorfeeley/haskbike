-- | Unit tests for server performance optimizations:
--
--   * Exact JSON equivalence between direct @toEncoding@ / 'FastJSON'
--     serializers and reference @toJSON@ instances.
--   * Lossless step-function fidelity of 'dedupStationStatusVis'.
--   * Bounded eviction, TTL expiry, and single-flight coalescing of 'TtlCache'.
--   * Single-pass equivalence of 'DockingHeader' and 'ChargingHeader'.
module TestOptimizations
     ( tests
     ) where

import           Control.Concurrent                                  ( threadDelay )

import           Data.Aeson                                          ( ToJSON (toJSON), Value, decode, encode )
import           Data.IORef                                          ( atomicModifyIORef', newIORef, readIORef )
import           Data.Maybe                                          ( listToMaybe )
import qualified Data.Text                                           as T
import           Data.Time                                           ( NominalDiffTime, UTCTime (..), addUTCTime,
                                                                       fromGregorian, secondsToDiffTime,
                                                                       secondsToNominalDiffTime )
import qualified Data.Vector                                         as Vector

import           Database.Beam.Backend                               ( SqlSerial (SqlSerial) )

import           Effectful                                           ( liftIO, runEff )
import           Effectful.Concurrent                                ( runConcurrent )
import           Effectful.Concurrent.Async                          ( mapConcurrently )

import qualified Haskbike.API.StationInformation                     as AT
import qualified Haskbike.API.StationStatus                          as AT
import qualified Haskbike.API.VehicleType                            as AT
import           Haskbike.Database.EndpointQueried                   ( EndpointQueried (..) )
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Operations.Factors
import           Haskbike.Database.StatusVariationQuery              ( StatusVariationQuery (..) )
import qualified Haskbike.Database.Tables.StationInformation         as DB
import qualified Haskbike.Database.Tables.StationOccupancy           as DB
import qualified Haskbike.Database.Tables.StationStatus              as DB
import           Haskbike.Server.Cache.TTL                           ( cacheControlForRange, cacheControlHistorical,
                                                                       cacheControlLive, lookupOrFill,
                                                                       lookupOrFillMaybe, newTtlCache )
import           Haskbike.Server.Components.ChargingHeader           ( ChargingHeader (..), sumTuples )
import           Haskbike.Server.Components.DockingHeader            ( DockingHeader (..),
                                                                       dockingHeaderFromEventCounts )
import           Haskbike.Server.Data.FastJSON
import           Haskbike.Server.Data.QueryHistory                   ( QueryHistoryDetailRecord (..),
                                                                       QueryHistoryRecord (..) )
import           Haskbike.Server.Data.StationList                    ( StationListRecord (..) )
import           Haskbike.Server.Data.StationStatusVisualization     ( StationStatusVisualization (..),
                                                                       dedupStationStatusVis )
import           Haskbike.Server.Data.SystemInformationVisualization ( SystemInformationCountVisualization (..) )

import           Lucid                                               ( renderText, toHtml )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "Server Optimizations"
  [ jsonEncodingEquivalenceTests
  , dedupTests
  , ttlCacheTests
  , cacheControlTests
  , headerAggregationTests
  ]


-- * Fixtures

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 16) (secondsToDiffTime 3600)

sampleInfo :: DB.StationInformation
sampleInfo = DB.StationInformation
  { DB._infoId                    = SqlSerial 42
  , DB._infoStationId             = 7001
  , DB._infoName                  = "Wellesley Station Green P"
  , DB._infoPhysicalConfiguration = Just (DB.BeamPhysicalConfiguration AT.ElectricBikeStation)
  , DB._infoLat                   = 43.664964
  , DB._infoLon                   = -79.38355
  , DB._infoAltitude              = Just 0.0
  , DB._infoAddress               = Just "Yonge / Wellesley"
  , DB._infoCapacity              = 23
  , DB._infoIsChargingStation     = True
  , DB._infoRentalMethods         = Vector.fromList
      [ DB.BeamRentalMethod AT.Key
      , DB.BeamRentalMethod AT.TransitCard
      , DB.BeamRentalMethod AT.CreditCard
      , DB.BeamRentalMethod AT.Phone
      ]
  , DB._infoIsValetStation        = False
  , DB._infoIsVirtualStation      = False
  , DB._infoGroups                = Vector.fromList ["grp-1"]
  , DB._infoObcn                  = Just "416-617-9576"
  , DB._infoNearbyDistance        = 500.0
  , DB._infoBluetoothId           = Just "bt-123"
  , DB._infoRideCodeSupport       = True
  , DB._infoRentalUris            = Vector.fromList ["", "", ""]
  , DB._infoActive                = True
  , DB._infoReported              = t0
  }

sampleStatus :: DB.StationStatus
sampleStatus = DB.StationStatus
  { DB._statusCommon = DB.StationStatusCommon
      { DB._statusInfoId            = DB.StationInformationId 7001 t0
      , DB._statusStationId         = 7001
      , DB._statusLastReported      = addUTCTime 60 t0
      , DB._statusNumBikesAvailable = 14
      , DB._statusNumBikesDisabled  = 2
      , DB._statusNumDocksAvailable = 6
      , DB._statusNumDocksDisabled  = 1
      , DB._statusIsChargingStation = True
      }
  , DB._statusStatus                = DB.BeamStationStatusString AT.InService
  , DB._statusIsInstalled           = True
  , DB._statusIsRenting             = True
  , DB._statusIsReturning           = True
  , DB._statusTraffic               = Nothing
  , DB._statusVehicleDocksAvailable = 6
  , DB._statusVehicleTypesAvailable = DB.VehicleTypeMixin
      { DB._availableBoost          = 1
      , DB._availableIconic         = 5
      , DB._availableEfit           = 2
      , DB._availableEfitG5         = 3
      , DB._availableChloe          = 0
      , DB._availableCosmo          = 1
      , DB._availableAstro          = 2
      , DB._availableMetro          = 0
      , DB._availableMetroBase      = 0
      , DB._availableMetroConnected = 0
      , DB._availableTrailer        = 0
      }
  }

sampleVis :: Int -> Int -> Int -> StationStatusVisualization
sampleVis offsetSec bikes docks = StationStatusVisualization
  { _statusVisStationId       = Just 7001
  , _statusVisLastReported    = addUTCTime (fromIntegral offsetSec) t0
  , _statusVisChargingStation = True
  , _statusVisBikesAvailable  = bikes
  , _statusVisBikesDisabled   = 1
  , _statusVisDocksAvailable  = docks
  , _statusVisDocksDisabled   = 0
  , _statusVisAvailableBoost  = 0
  , _statusVisAvailableIconic = bikes
  , _statusVisAvailableEfit   = 0
  , _statusVisAvailableEfitG5 = 0
  , _statusVisAvailableChloe  = 0
  , _statusVisAvailableCosmo  = 0
  , _statusVisAvailableAstro  = 0
  , _statusVisAvailableMetro  = 0
  }

sampleIntegral :: StatusIntegral
sampleIntegral = StatusIntegral
  { intStatusStationId                    = 7001
  , intStatusVariation                    = StatusVariationQuery (Just 7001) []
  , intStatusCharging                     = True
  , intStatusCapacity                     = 23
  , intStatusTotalSeconds                 = 86400
  , intStatusSecBikesAvailable            = 500000
  , intStatusSecBikesDisabled             = 10000
  , intStatusSecDocksAvailable            = 400000
  , intStatusSecDocksDisabled             = 5000
  , intStatusSecBoostAvailable            = 1000
  , intStatusSecIconicAvailable           = 300000
  , intStatusSecEfitAvailable             = 80000
  , intStatusSecEfitG5Available           = 70000
  , intStatusSecChloeAvailable            = 5000
  , intStatusSecCosmoAvailable            = 10000
  , intStatusSecAstroAvailable            = 20000
  , intStatusSecMetroAvailable            = 14000
  , intStatusSecMetroBaseAvailable        = 0
  , intStatusSecMetroConnectedAvailable   = 0
  , intStatusSecTrailerAvailable          = 0
  }

sampleDocking :: DockingEventsCount
sampleDocking = DockingEventsCount
  sampleInfo
  (StatusVariationQuery (Just 7001) [])
  (EventsCountResult AT.Boost          (-1) 2)
  (EventsCountResult AT.Iconic         (-10) 12)
  (EventsCountResult AT.EFit           (-3) 4)
  (EventsCountResult AT.EFitG5         (-5) 6)
  (EventsCountResult AT.CHLOE          (-2) 1)
  (EventsCountResult AT.Cosmo          (-4) 5)
  (EventsCountResult AT.Astro          (-6) 7)
  (EventsCountResult AT.Metro          (-1) 1)
  (EventsCountResult AT.MetroBase      (-2) 3)
  (EventsCountResult AT.MetroConnected (-1) 2)
  (EventsCountResult AT.Trailer        (-9) 9)

assertEncodingMatchesToJSON :: ToJSON a => String -> a -> Assertion
assertEncodingMatchesToJSON label val =
  let decoded :: Maybe Value
      decoded = decode (encode val)
  in assertEqual (label <> ": toEncoding must match toJSON") (Just (toJSON val)) decoded


-- * 1. JSON toEncoding Equivalence Tests

jsonEncodingEquivalenceTests :: TestTree
jsonEncodingEquivalenceTests = testGroup "JSON toEncoding equivalence"
  [ testCase "StationStatusVisualization" $
      assertEncodingMatchesToJSON "StationStatusVisualization" (sampleVis 0 10 5)

  , testCase "StationListRecord (non-empty rental_methods)" $
      assertEncodingMatchesToJSON "StationListRecord" (StationListRecord sampleInfo sampleStatus)

  , testCase "StationListRecord (empty rental_methods & Nothing physical_configuration)" $ do
      let info2 = sampleInfo
            { DB._infoRentalMethods         = Vector.empty
            , DB._infoPhysicalConfiguration = Nothing
            , DB._infoObcn                  = Nothing
            , DB._infoBluetoothId           = Nothing
            }
      assertEncodingMatchesToJSON "StationListRecord minimal" (StationListRecord info2 sampleStatus)

  , testCase "FastEmptyFullRecord & PreEncodedJSON list" $ do
      let ef  = DB.emptyFullFromSecs (Just (120 :: Int)) (Just (300 :: Int))
          rec = DB.EmptyFullRecord sampleInfo sampleStatus ef
      assertEncodingMatchesToJSON "FastEmptyFullRecord" (FastEmptyFullRecord rec)
      let pre = encodePreEncodedList encodeEmptyFullRecord [rec]
      assertEqual "PreEncodedJSON matches [EmptyFullRecord]"
        (Just (toJSON [rec]))
        (decode (encode pre) :: Maybe Value)

  , testCase "FastStatusIntegral" $
      assertEncodingMatchesToJSON "FastStatusIntegral" (FastStatusIntegral sampleIntegral)

  , testCase "FastStatusFactor" $
      assertEncodingMatchesToJSON "FastStatusFactor" (FastStatusFactor (integralToFactor sampleIntegral))

  , testCase "FastDockingEventsCount" $
      assertEncodingMatchesToJSON "FastDockingEventsCount" (FastDockingEventsCount sampleDocking)

  , testCase "FastChargingEvent" $
      assertEncodingMatchesToJSON "FastChargingEvent" (FastChargingEvent (ChargingEvent AT.EFitG5 7))

  , testCase "SystemInformationCountVisualization" $
      assertEncodingMatchesToJSON "SystemInformationCountVisualization"
        (SystemInformationCountVisualization t0 1062 7200 1800)

  , testCase "QueryHistoryRecord" $ do
      let det = QueryHistoryDetailRecord 100 (secondsToNominalDiffTime 30) (Just t0)
          rec = QueryHistoryRecord StationStatusEP det det det
      assertEncodingMatchesToJSON "QueryHistoryRecord" rec
  ]


-- * 2. Consecutive Unchanged-State Deduplication Tests

-- | Evaluate a @step-after@ step function at timestamp @t@ given a sorted
-- non-empty series: returns the last observation with @last_reported <= t@.
evalStepAfter :: [StationStatusVisualization] -> UTCTime -> Maybe Int
evalStepAfter series t =
  case filter (\r -> _statusVisLastReported r <= t) series of
    [] -> Nothing
    xs -> Just (_statusVisBikesAvailable (last xs))

dedupTests :: TestTree
dedupTests = testGroup "dedupStationStatusVis"
  [ testCase "empty and singleton lists unchanged" $ do
      dedupStationStatusVis [] @?= []
      let s = sampleVis 0 5 10
      dedupStationStatusVis [s] @?= [s]

  , testCase "all-identical series collapses to [first, last]" $ do
      let series = [sampleVis (i * 60) 5 10 | i <- [0 :: Int .. 99]]
          deduped = dedupStationStatusVis series
      length deduped @?= 2
      listToMaybe deduped @?= listToMaybe series
      listToMaybe (reverse deduped) @?= listToMaybe (reverse series)

  , testCase "preserves every transition and exact step-after value at every timestamp" $ do
      let series =
            [ sampleVis 0   5 10
            , sampleVis 60  5 10
            , sampleVis 120 5 10
            , sampleVis 180 4 11 -- transition 1
            , sampleVis 240 4 11
            , sampleVis 300 4 11
            , sampleVis 360 7 8  -- transition 2
            , sampleVis 420 7 8
            , sampleVis 480 7 8  -- final anchor
            ]
          deduped = dedupStationStatusVis series
      -- Expect: t=0 (first), t=180 (change), t=360 (change), t=480 (last)
      map _statusVisLastReported deduped @?=
        map (\s -> addUTCTime (fromIntegral s) t0) ([0, 180, 360, 480] :: [Int])
      -- Verify exact step-after equivalence at every 30-second sample point
      let sampleTimes = [addUTCTime (fromIntegral s) t0 | s <- [0, 30 .. 510 :: Int]]
      map (evalStepAfter deduped) sampleTimes @?= map (evalStepAfter series) sampleTimes

  , testCase "final row changing is not duplicated" $ do
      let series = [sampleVis 0 5 10, sampleVis 60 5 10, sampleVis 120 6 9]
          deduped = dedupStationStatusVis series
      length deduped @?= 2
      deduped @?= [sampleVis 0 5 10, sampleVis 120 6 9]
  ]


-- * 3. Bounded Single-Flight TTL Cache Tests

ttlCacheTests :: TestTree
ttlCacheTests = testGroup "TtlCache"
  [ testCase "caches hit within TTL and refreshes after expiry" $ runEff $ do
      cache <- newTtlCache 4 (0.05 :: NominalDiffTime)
      calls <- liftIO $ newIORef (0 :: Int)
      let fill = liftIO $ atomicModifyIORef' calls (\n -> (n + 1, n + 1))
      v1 <- lookupOrFill cache ("k" :: T.Text) fill
      v2 <- lookupOrFill cache "k" fill
      liftIO $ do
        v1 @?= 1
        v2 @?= 1
        threadDelay 70000 -- 70ms > 50ms TTL
      v3 <- lookupOrFill cache "k" fill
      liftIO $ v3 @?= 2

  , testCase "single-flight coalesces concurrent cold misses into one fill" $
      runEff . runConcurrent $ do
        cache <- newTtlCache 4 (10 :: NominalDiffTime)
        calls <- liftIO $ newIORef (0 :: Int)
        let slowFill = liftIO $ do
              threadDelay 40000
              atomicModifyIORef' calls (\n -> (n + 1, n + 1))
        results <- mapConcurrently (\_ -> lookupOrFill cache ("hot" :: T.Text) slowFill) [1 :: Int .. 8]
        totalCalls <- liftIO $ readIORef calls
        liftIO $ do
          totalCalls @?= 1
          results @?= replicate 8 1

  , testCase "bounded eviction keeps hot entries when historical keys fill cache" $ runEff $ do
      cache <- newTtlCache 2 (10 :: NominalDiffTime)
      calls <- liftIO $ newIORef (0 :: Int)
      let fill = liftIO $ atomicModifyIORef' calls (\n -> (n + 1, n + 1))
      _ <- lookupOrFill cache (1 :: Int) fill
      liftIO $ threadDelay 5000
      _ <- lookupOrFill cache (2 :: Int) fill
      liftIO $ threadDelay 5000
      _ <- lookupOrFill cache (3 :: Int) fill -- evicts key 1 (earliest expiry), keeps 2 and 3
      v2 <- lookupOrFill cache (2 :: Int) fill
      v3 <- lookupOrFill cache (3 :: Int) fill
      liftIO $ do
        v2 @?= 2
        v3 @?= 3
        totalCalls <- readIORef calls
        totalCalls @?= 3

  , testCase "lookupOrFillMaybe does not cache Nothing" $ runEff $ do
      cache <- newTtlCache 4 (10 :: NominalDiffTime)
      calls <- liftIO $ newIORef (0 :: Int)
      let fillNothing = liftIO $ atomicModifyIORef' calls (\n -> (n + 1, Nothing :: Maybe Int))
      r1 <- lookupOrFillMaybe cache ("x" :: T.Text) fillNothing
      r2 <- lookupOrFillMaybe cache "x" fillNothing
      totalCalls <- liftIO $ readIORef calls
      liftIO $ do
        r1 @?= Nothing
        r2 @?= Nothing
        totalCalls @?= 2
  ]


-- * 4. Cache-Control Helper Tests

cacheControlTests :: TestTree
cacheControlTests = testGroup "Cache-Control headers"
  [ testCase "rolling/now range returns live Cache-Control" $ do
      cacheControlForRange t0 Nothing @?= cacheControlLive
      cacheControlForRange t0 (Just (addUTCTime (-60) t0)) @?= cacheControlLive

  , testCase "historical range >5m in the past returns historical Cache-Control" $
      cacheControlForRange t0 (Just (addUTCTime (-600) t0)) @?= cacheControlHistorical
  ]


-- * 5. Single-Pass Header Aggregation Tests

headerAggregationTests :: TestTree
headerAggregationTests = testGroup "Single-pass header aggregation"
  [ testCase "DockingHeader single-pass matches DockingHeaderTotals from EventsCountResult" $ do
      let events = [sampleDocking, sampleDocking]
          asResults =
            [ EventsCountResult AT.Boost          (-2)  4
            , EventsCountResult AT.Iconic         (-20) 24
            , EventsCountResult AT.EFit           (-6)  8
            , EventsCountResult AT.EFitG5         (-10) 12
            , EventsCountResult AT.CHLOE          (-4)  2
            , EventsCountResult AT.Cosmo          (-8)  10
            , EventsCountResult AT.Astro          (-12) 14
            , EventsCountResult AT.Metro          (-2)  2
            , EventsCountResult AT.MetroBase      (-4)  6
            , EventsCountResult AT.MetroConnected (-2)  4
            , EventsCountResult AT.Trailer        (-18) 18
            ]
          html1 = renderText (toHtml (DockingHeader events))
          html2 = renderText (toHtml (dockingHeaderFromEventCounts asResults))
      html1 @?= html2

  , testCase "ChargingHeader strict sumTuples matches ChargingHeaderTotals" $ do
      let rows =
            [ (sampleInfo, -5, 1, 2, 1, 1, 0)
            , (sampleInfo, -3, 0, 1, 0, 1, 1)
            ]
      sumTuples rows @?= (-8, 1, 3, 1, 2, 1)
      renderText (toHtml (ChargingHeader rows))
        @?= renderText (toHtml (ChargingHeaderTotals (-8, 1, 3, 1, 2, 1)))
  ]
