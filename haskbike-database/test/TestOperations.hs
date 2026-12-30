{-# LANGUAGE BlockArguments            #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE FlexibleInstances         #-}
{-# LANGUAGE ImpredicativeTypes        #-}
{-# LANGUAGE MultiParamTypeClasses     #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE UndecidableInstances      #-}

-- | Test the database's charging count calculations and docking/undocking counts.

module TestOperations
     ( unit_cacheStationOccupancy
     , unit_newQueryHelpersAndFixes
     , unit_occupancyPartialCacheNoPoison
     , unit_queryFieldIntegrals
     , unit_queryLatestSystemInfoOrdersChangePoints
     , unit_queryStatusFactors
     , unit_stationEmptyTime
     , unit_stationEmptyTimeExported
     , unit_statusBetweenVisDedupEquivalence
     ) where

import           Control.Lens                                   ( (^.) )
import           Control.Monad                                  ( forM_, void )

import qualified Data.Aeson                                     as Aeson
import           Data.Fixed                                     ( Pico )
import           Data.Int                                       ( Int32 )
import           Data.List                                      ( sort )
import           Data.Time

import           Database.Beam                                  hiding ( Database )

import           Effectful

import qualified Haskbike.API.StationInformation                as AT
import qualified Haskbike.API.StationStatus                     as AT
import qualified Haskbike.API.SystemInformation                 as SysInfo
import           Haskbike.API.Utils
import           Haskbike.API.VehicleType                       ( TorontoVehicleType (..) )
import           Haskbike.Database.BeamConvertable              ( convertToBeam )
import           Haskbike.Database.BikeShare                    ( bikeshareDb, bikeshareQueryLog,
                                                                  bikeshareStationStatusChanges, migrateDB )
import           Haskbike.Database.EndpointQueried              ( EndpointQueried (..) )
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Expressions                  ( StationStatusVisRow, StationStatusVisRowT (..),
                                                                  infoByIdQ, queryChargingInfrastructure,
                                                                  queryStationBefore, statusBetween,
                                                                  statusBetweenVisDedup )
import           Haskbike.Database.Operations
import           Haskbike.Database.Operations.Factors
import           Haskbike.Database.Operations.QueryHistory      ( queryHistory, queryHistoryBetween )
import           Haskbike.Database.Operations.StationOccupancy
import           Haskbike.Database.Operations.SystemInformation ( queryLatestSystemInfo )
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.QueryLogs             ( QueryResult (..) )
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationOccupancy
import           Haskbike.Database.Tables.StationStatus         ( StationStatus, statusIsChargingStation,
                                                                  statusLastReported, statusNumBikesAvailable,
                                                                  statusNumBikesDisabled, statusNumDocksAvailable,
                                                                  statusNumDocksDisabled, vehicleTypesAvailableAstro,
                                                                  vehicleTypesAvailableBoost,
                                                                  vehicleTypesAvailableChloe,
                                                                  vehicleTypesAvailableCosmo, vehicleTypesAvailableEfit,
                                                                  vehicleTypesAvailableEfitG5,
                                                                  vehicleTypesAvailableIconic,
                                                                  vehicleTypesAvailableMetro )
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Database.Test.Utils
import           Haskbike.Effects.Database                      ( Database, withPostgres )
import           Haskbike.Effects.Log                           ( Log )

import           Test.Tasty.HUnit


-- * Test units.

-- | HUnit test to query each column multiplied by the time delta (in seconds) between the previous row.
unit_queryFieldIntegrals :: IO ()
unit_queryFieldIntegrals = withTempDbM Silent (setupTestDatabase >> initDBWithExportedData) $ do
  let variation = StatusVariationQuery (Just 7001) [ EarliestTime (UTCTime (fromGregorian 2023 10 30) (timeOfDayToTime midnight))
                                                   , LatestTime   (UTCTime (fromGregorian 2023 10 31) (timeOfDayToTime midnight))
                                                   ]
  -- Verified with a spreadsheet.
  let expected7001 =
        StatusIntegral { intStatusStationId          = 7001
                       , intStatusVariation          = variation
                       , intStatusCharging           = True
                       , intStatusCapacity           = 23
                       , intStatusTotalSeconds       = 42805
                       , intStatusSecBikesAvailable  = 296528
                       , intStatusSecBikesDisabled   = 496422
                       , intStatusSecDocksAvailable  = 191565
                       , intStatusSecDocksDisabled   = 0
                       , intStatusSecBoostAvailable  = 0
                       , intStatusSecIconicAvailable = 62361
                       , intStatusSecEfitAvailable   = 54744
                       , intStatusSecEfitG5Available = 179423
                       , intStatusSecChloeAvailable  = 0
                       , intStatusSecCosmoAvailable  = 0
                       , intStatusSecAstroAvailable          = 0
                       , intStatusSecMetroAvailable          = 0
                       , intStatusSecMetroBaseAvailable      = 0
                       , intStatusSecMetroConnectedAvailable = 0
                       , intStatusSecTrailerAvailable        = 0
                       }

  integrals <- queryIntegratedStatus variation

  liftIO $ assertEqual "Expected values of column integrals" [expected7001] integrals

-- | HUnit test to calculate usage factors (query each column multiplied by the time delta (in seconds) between the previous row, divided by total time, divided by capacity).
unit_queryStatusFactors :: IO ()
unit_queryStatusFactors = withTempDbM Silent (setupTestDatabase >> initDBWithExportedData) $ do
  let variation = StatusVariationQuery (Just 7001) [ EarliestTime (UTCTime (fromGregorian 2023 10 30) (timeOfDayToTime midnight))
                                                   , LatestTime   (UTCTime (fromGregorian 2023 10 31) (timeOfDayToTime midnight))
                                                   ]
  let expected7001 =
        StatusFactor { statusFactorStationId       = 7001
                     , statusFactorVariation       = variation
                     , statusFactorCharging        = True
                     , statusFactorCapacity        = 23
                     , statusFactorTotalSeconds    = 42805
                     , statusFactorBikesAvailable  = 0.3011919574612881
                     , statusFactorBikesDisabled   = 0.5042300015743792
                     , statusFactorDocksAvailable  = 0.19457804096433268
                     , statusFactorDocksDisabled   = 0.0
                     , statusFactorBoostAvailable  = 0.0
                     , statusFactorIconicAvailable = 6.334184852440035e-2
                     , statusFactorEfitAvailable   = 5.560504410801258e-2
                     , statusFactorEfitG5Available = 0.18224506482887512
                     , statusFactorChloeAvailable  = 0.0
                     , statusFactorCosmoAvailable  = 0.0
                     , statusFactorAstroAvailable                   = 0.0
                     , statusFactorMetroAvailable                   = 0.0
                     , statusFactorMetroBaseAvailable               = 0.0
                     , statusFactorMetroConnectedAvailable          = 0.0
                     , statusFactorTrailerAvailable                 = 0.0
                     , statusFactorNormalizedBoostAvailable         = 0.0
                     , statusFactorNormalizedIconicAvailable        = 0.2103039173366428
                     , statusFactorNormalizedEfitAvailable          = 0.18461662979549995
                     , statusFactorNormalizedEfitG5Available        = 0.6050794528678574
                     , statusFactorNormalizedChloeAvailable         = 0.0
                     , statusFactorNormalizedCosmoAvailable         = 0.0
                     , statusFactorNormalizedAstroAvailable         = 0.0
                     , statusFactorNormalizedMetroAvailable         = 0.0
                     , statusFactorNormalizedMetroBaseAvailable     = 0.0
                     , statusFactorNormalizedMetroConnectedAvailable = 0.0
                     }

  integrals <- queryStatusFactors variation

  liftIO $ assertEqual "Expected status factors" [expected7001] integrals

  liftIO $ assertEqual "Expected sum of status factors equals 1.0" 1.0 (sumStatusFactors expected7001)

  liftIO $ assertEqual "Expected sum of normalized bike status factors equals 1.0" 1.0 (sumBikeStatusFactors expected7001)


-- | Test station empty query.
unit_stationEmptyTime :: IO ()
unit_stationEmptyTime = withTempDbM Silent setupTestDatabase $ do
  insertStationInformation [(ct, manualStationInformation)]
  insertStationStatus statusInsert

  check 1 (Just (calendarTimeTime nominalDay))
  check 2 (Just (calendarTimeTime (nominalDay / 2)))
  check 3 (Just (calendarTimeTime 0))
  check 4 (Just (calendarTimeTime nominalDay))
  check 5 (Just (calendarTimeTime (nominalDay / 4)))
  check 6 (Just (calendarTimeTime (60*5)))
  check 7 (Just (calendarTimeTime (60*5)))

  where
    ct = UTCTime (fromGregorian 2023 01 01) (timeOfDayToTime (TimeOfDay 0 0 0))

    statusInsert :: [AT.StationStatus]
    statusInsert = map (stationStatusFromSimple baseStatus) simpleStatus

    simpleStatus :: [StationStatusSimple]
    simpleStatus =
      map (\(d, t, (bikesAv, docksAv)) ->
             StationStatusSimple 7001 (UTCTime d (timeOfDayToTime t)) 0 bikesAv 0 docksAv 0 bikesAv 0 0
          )
      [ (fromGregorian 2023 01 01, TimeOfDay  0 0 0,  (0, 0))
      , (fromGregorian 2023 01 01, TimeOfDay 12 0 0,  (0, 0))

      , (fromGregorian 2023 01 02, TimeOfDay  0 0 0,  (0, 0))
      , (fromGregorian 2023 01 02, TimeOfDay 12 0 0,  (1, 0))

      -- No data for day 3 intentionally.

      , (fromGregorian 2023 01 04, TimeOfDay 00 00 00, (0, 0))

      , (fromGregorian 2023 01 05, TimeOfDay 00 00 00, (1, 0))
      , (fromGregorian 2023 01 05, TimeOfDay 06 00 00, (1, 0))
      , (fromGregorian 2023 01 05, TimeOfDay 12 00 00, (0, 0))
      , (fromGregorian 2023 01 05, TimeOfDay 18 00 00, (1, 0))

      , (fromGregorian 2023 01 06, TimeOfDay 00 00 00, (1, 0))
      , (fromGregorian 2023 01 06, TimeOfDay 23 55 00, (0, 0))

      , (fromGregorian 2023 01 07, TimeOfDay 00 05 00, (1, 0))
      ]

toDuration :: Pico -> CalendarDiffTime
toDuration = calendarTimeTime . secondsToNominalDiffTime

check :: (Database :> es, Log :> es, IOE :> es)
      => DayOfMonth -> Maybe CalendarDiffTime -> Eff es ()
check d expected = do
  empty <- queryStationOccupancy 0 0 (Nothing :: Maybe Int32)
    (UTCTime (fromGregorian 2023 01 d)      (timeOfDayToTime (TimeOfDay 0 0 0)))
    (UTCTime (fromGregorian 2023 01 (d +1)) (timeOfDayToTime (TimeOfDay 0 0 0)))
  liftIO $ assertEqual ("Station empty time " <> show d) expected ((secondsToDuration . _stnOccEmptySec . snd . head) empty)
  where secondsToDuration Nothing  = Nothing
        secondsToDuration (Just x) = Just ((toDuration . fromIntegral) x)


unit_stationEmptyTimeExported :: IO ()
unit_stationEmptyTimeExported = withTempDbM Silent initSteps $ do
  result <- queryStationOccupancy 0 0 (Nothing :: Maybe Int32)
    (UTCTime (fromGregorian 2024 01 03) (timeOfDayToTime (TimeOfDay 0 0 0)))
    (UTCTime (fromGregorian 2024 01 04) (timeOfDayToTime (TimeOfDay 0 0 0)))

  liftIO $ case result of
    [(_inf, occ)] -> do
      -- FIXME: calculated in excel that we should be expecting 50595 seconds empty.
      assertEqual "Station empty time (exported)" (Just 51104) (_stnOccEmptySec occ)
      assertEqual "Station full time  (exported)" (Just 0)     (_stnOccFullSec  occ)
    [] -> assertFailure "No result returned."
    _ -> assertFailure "Multiple results returned."
  where
    initSteps = setupTestDatabase >> initDBWithExportedDataDate (Just 7001) startDay endDay
    startDay  = fromGregorian 2024 01 03
    endDay    = fromGregorian 2024 01 04

unit_cacheStationOccupancy :: IO ()
unit_cacheStationOccupancy = withTempDbM Silent initSteps $ do
  occ1 <- queryAndCacheOccupancy
  assertOccupancy 1 ((_stnOccCalculated . snd . head) occ1) occ1

  occ2 <- queryAndCacheOccupancy
  assertOccupancy 1 ((_stnOccCalculated . snd . head) occ2) occ2
  where
    initSteps = setupTestDatabase >> initDBWithExportedDataDate (Just 7001) startDay endDay
    startDay  = fromGregorian 2024 01 03
    endDay    = fromGregorian 2024 01 04
    expectedOccupancy calculated =
      [ StationOccupancy { _stnOccInfo        = StationInformationId 7001 (UTCTime (fromGregorian 2023 09 24) (timeOfDayToTime (TimeOfDay 17 58 22)))
                         , _stnOccCalculated  = calculated -- Use calculated time from returned record (since it defaults to the current time).
                         , _stnOccRangeStart  = UTCTime (fromGregorian 2024 01 03) (timeOfDayToTime (TimeOfDay 00 00 00))
                         , _stnOccRangeEnd    = UTCTime (fromGregorian 2024 01 04) (timeOfDayToTime (TimeOfDay 00 00 00))
                         , _stnOccEmptyThresh = 0
                         , _stnOccFullThresh  = 0
                         , _stnOccEmptySec    = Just 51104
                         , _stnOccFullSec     = Just 0
                         }
      ]
    queryAndCacheOccupancy =
      queryStationOccupancy 0 0
      (Nothing :: Maybe Int32)
      (UTCTime startDay (timeOfDayToTime midnight))
      (UTCTime endDay   (timeOfDayToTime midnight))

    assertOccupancy :: MonadIO m => Int -> UTCTime -> [(StationInformation, StationOccupancy)] -> m ()
    assertOccupancy expectedLength expectedCalculated occ = liftIO $ do
      assertEqual "Expected number of station occupancy records" expectedLength (length occ)
      assertEqual "Cached 1 station occupancy record" (expectedOccupancy expectedCalculated) (map snd occ)


-- | Verify that filling station_occupancy for a single station does not poison a subsequent
-- all-stations lookup, that all-stations lookups hit the cache once filled, and that
-- non-zero empty/full thresholds are preserved.
unit_occupancyPartialCacheNoPoison :: IO ()
unit_occupancyPartialCacheNoPoison = withTempDbM Silent setupTestDatabase $ do
  let ct     = UTCTime (fromGregorian 2023 01 01) 0
      startT = UTCTime (fromGregorian 2023 01 01) 0
      endT   = UTCTime (fromGregorian 2023 01 02) 0
      info1  = manualStationInformation { AT.infoStationId = 7001 }
      info2  = manualStationInformation { AT.infoStationId = 7002, AT.infoName = "Second Station" }
      mkSt sid t bikes docks =
        stationStatusFromSimple baseStatus (StationStatusSimple sid t 0 bikes 0 docks 0 bikes 0 0)
      statuses =
        [ mkSt 7001 (UTCTime (fromGregorian 2023 01 01) (timeOfDayToTime (TimeOfDay  0 0 0))) 0 10
        , mkSt 7001 (UTCTime (fromGregorian 2023 01 01) (timeOfDayToTime (TimeOfDay 12 0 0))) 5 5
        , mkSt 7002 (UTCTime (fromGregorian 2023 01 01) (timeOfDayToTime (TimeOfDay  0 0 0))) 1 10
        , mkSt 7002 (UTCTime (fromGregorian 2023 01 01) (timeOfDayToTime (TimeOfDay  6 0 0))) 0 10
        ]
  void $ insertStationInformation [(ct, info1), (ct, info2)]
  void $ insertStationStatus statuses

  -- 1. Single-station fill populates station_occupancy for 7001 only.
  single <- queryStationOccupancy 0 0 (Just (7001 :: Int32)) startT endT
  liftIO $ assertEqual "Single-station query returns 1 row" [7001] (map (_infoStationId . fst) single)

  -- 2. All-stations query MUST NOT be poisoned by the 1-station fill; it must return both stations.
  all1 <- queryStationOccupancy 0 0 (Nothing :: Maybe Int32) startT endT
  liftIO $ assertEqual "All-stations query returns both stations" [7001, 7002] (sort (map (_infoStationId . fst) all1))

  -- 3. Second all-stations query hits cache (identical calculated timestamps).
  all2 <- queryStationOccupancy 0 0 (Nothing :: Maybe Int32) startT endT
  liftIO $ assertEqual "Second all-stations query hits cache"
    (sort (map (\(_, o) -> (_unInformationStationId (_stnOccInfo o), _stnOccCalculated o)) all1))
    (sort (map (\(_, o) -> (_unInformationStationId (_stnOccInfo o), _stnOccCalculated o)) all2))

  -- 4. Non-zero thresholds are respected (not hardcoded to 0 0).
  thresh <- queryStationOccupancy 1 2 (Nothing :: Maybe Int32) startT endT
  liftIO $ assertEqual "Thresholds preserved" [(1, 2), (1, 2)]
    (map (\(_, o) -> (_stnOccEmptyThresh o, _stnOccFullThresh o)) thresh)


-- | Verify new query helpers, FromField decoding, rental_uris 0-based roundtrip,
-- bluetooth_id churn suppression, charging infrastructure deactivation fix,
-- queryHistoryBetween telescoping stats, and migration idempotency.
unit_newQueryHelpersAndFixes :: IO ()
unit_newQueryHelpersAndFixes = withTempDbM Silent setupTestDatabase $ do
  let t0 = UTCTime (fromGregorian 2024 05 01) (timeOfDayToTime (TimeOfDay 0 0 0))
      t1 = UTCTime (fromGregorian 2024 05 01) (timeOfDayToTime (TimeOfDay 0 5 0))
      t2 = UTCTime (fromGregorian 2024 05 01) (timeOfDayToTime (TimeOfDay 0 10 0))
      baseInfo = manualStationInformation
        { AT.infoStationId             = 8001
        , AT.infoPhysicalConfiguration = Just AT.RegularLitMapFrame
        , AT.infoRentalMethods         = Just [AT.Key, AT.TransitCard, AT.CreditCard, AT.Phone]
        , AT.infoIsChargingStation     = True
        , AT.infoCapacity              = 20
        , AT.infoBluetoothId           = "bt-initial"
        , AT.infoRentalUris            = AT.RentalURIs "android://a" "ios://i" "https://w"
        }
      info2 = baseInfo
        { AT.infoStationId             = 8002
        , AT.infoName                  = "Station 8002"
        , AT.infoPhysicalConfiguration = Just AT.SmartLitMapFrame
        , AT.infoCapacity              = 15
        }

  -- 1. Insert stations and check FromField + 0-based rental_uris roundtrip.
  ins1 <- insertStationInformation [(t0, baseInfo), (t0, info2)]
  liftIO $ assertEqual "Inserted 2 station_information rows" 2 (length ins1)
  let roundtripped1 = [ fromBeamStationInformationToJSON r | r <- ins1, _infoStationId r == 8001 ]
  liftIO $ case roundtripped1 of
    [r] -> do
      assertEqual "RegularLitMapFrame roundtrips without prefix truncation"
        (Just AT.RegularLitMapFrame) (AT.infoPhysicalConfiguration r)
      assertEqual "All RentalMethods roundtrip including TransitCard"
        (Just [AT.Key, AT.TransitCard, AT.CreditCard, AT.Phone]) (AT.infoRentalMethods r)
      assertEqual "RentalURIs 0-based indices roundtrip cleanly"
        (AT.RentalURIs "android://a" "ios://i" "https://w") (AT.infoRentalUris r)
    _ -> assertFailure "Expected exactly one row for station 8001"

  -- 2. Flapping bluetooth_id alone must NOT insert a new station_information row.
  insFlap <- insertStationInformation [(t1, baseInfo { AT.infoBluetoothId = "bt-rotated" })]
  liftIO $ assertEqual "Bluetooth ID rotation does not trigger insert" 0 (length insFlap)

  -- 3. Deactivating charging station 8002 at t1: queryChargingInfrastructure must exclude it at t2.
  void $ insertStationInformation [(t1, info2 { AT.infoIsChargingStation = False })]
  infraAtT0 <- queryChargingInfrastructure t0
  infraAtT2 <- queryChargingInfrastructure t2
  liftIO $ assertEqual "Charging infra at t0 includes both stations" (Just (2, 35)) infraAtT0
  liftIO $ assertEqual "Charging infra at t2 excludes deactivated 8002" (Just (1, 20)) infraAtT2

  -- 4. Insert statuses and check infoByIdQ, queryStationStatusLatest, queryStationBefore,
  -- queryCurrentSystemStatusSnapshot, queryDockingEventsTotal, queryChargingEventsTotal.
  let st8001_0 = stationStatusFromSimple baseStatus (StationStatusSimple 8001 t0 1 5 2 10 0 2 2 1)
      st8001_1 = stationStatusFromSimple baseStatus (StationStatusSimple 8001 t1 1 7 1  9 0 2 3 2)
      st8002_1 = stationStatusFromSimple baseStatus (StationStatusSimple 8002 t1 0 3 0 12 0 3 0 0)
  void $ insertStationStatus [st8001_0, st8001_1, st8002_1]

  byId <- infoByIdQ 8001
  liftIO $ assertEqual "infoByIdQ returns station 8001 without touching station_status" [8001] (map _infoStationId byId)

  latest8001 <- queryStationStatusLatest 8001
  latestMiss <- queryStationStatusLatest 99999
  liftIO $ assertEqual "queryStationStatusLatest returns latest timestamp" (Just t1) ((^. statusLastReported) <$> latest8001)
  liftIO $ assertEqual "queryStationStatusLatest returns Nothing for unknown ID" Nothing latestMiss

  beforeT2 <- queryStationBefore t2
  liftIO $ assertEqual "queryStationBefore returns both stations" [8001, 8002] (sort (map (_infoStationId . fst) beforeT2))
  liftIO $ assertEqual "queryStationBefore bikes sum" 10 (sum (map ((^. statusNumBikesAvailable) . snd) beforeT2))

  snap <- queryCurrentSystemStatusSnapshot
  liftIO $ case snap of
    Just (snapT, ba, bd, da, dd, _) -> do
      assertEqual "Snapshot timestamp" t1 snapT
      assertEqual "Snapshot bikes avail" 10 ba
      assertEqual "Snapshot bikes disab" 1 bd
      assertEqual "Snapshot docks avail" 21 da
      assertEqual "Snapshot docks disab" 0 dd
    Nothing -> assertFailure "Expected Just snapshot"

  let var = StatusVariationQuery Nothing [EarliestTime t0, LatestTime t2]
  dockRows <- queryDockingEventsCount var
  dockTot  <- queryDockingEventsTotal var
  liftIO $ assertEqual "queryDockingEventsTotal dockings matches per-station sum"
    (sumEvents Docking (allBikeEvents dockRows))
    (sumEvents Docking (filter ((/= Trailer) . _eventsCountBikeType) dockTot))
  liftIO $ assertEqual "queryDockingEventsTotal undockings matches per-station sum"
    (sumEvents Undocking (allBikeEvents dockRows))
    (sumEvents Undocking (filter ((/= Trailer) . _eventsCountBikeType) dockTot))

  chgRows <- queryChargingEventsCount var
  chgTot  <- queryChargingEventsTotal var
  let sumChg = foldr (\(_, a1, b1, c1, d1, e1, f1) (a2, b2, c2, d2, e2, f2) ->
                       (a1 + a2, b1 + b2, c1 + c2, d1 + d2, e1 + e2, f1 + f2))
                     (0, 0, 0, 0, 0, 0) chgRows
  liftIO $ assertEqual "queryChargingEventsTotal matches per-station sum" sumChg chgTot
  liftIO $ assertEqual "Expected 1 charging event (EFit+EFitG5)" (-1, 1, 1, 0, 0, 0) chgTot

  -- 5. queryHistoryBetween & queryHistory telescoping averages (including 0-failure endpoint).
  let qLogs =
        [ QuerySuccess (UTCTime (fromGregorian 2024 05 01) 0)   StationStatusEP
        , QuerySuccess (UTCTime (fromGregorian 2024 05 01) 30)  StationStatusEP
        , QueryFailure (UTCTime (fromGregorian 2024 05 01) 60)  StationStatusEP "err" (Aeson.object [])
        , QuerySuccess (UTCTime (fromGregorian 2024 05 01) 120) StationStatusEP
        , QuerySuccess (UTCTime (fromGregorian 2024 05 01) 0)   VersionsEP
        , QuerySuccess (UTCTime (fromGregorian 2024 05 01) 60)  VersionsEP
        ]
  withPostgres $ runInsert $
    insert (bikeshareDb ^. bikeshareQueryLog)
    (insertExpressions (map convertToBeam qLogs))

  histAll <- queryHistory (Just StationStatusEP)
  liftIO $ case histAll of
    [(ep, (totC, totAvg, totMax), (okC, okAvg, _), (flC, flAvg, _))] -> do
      assertEqual "Endpoint" StationStatusEP ep
      assertEqual "Total count" 4 totC
      assertEqual "Total avg = (120 - 0)/4" 30.0 totAvg
      assertEqual "Total latest" (Just (UTCTime (fromGregorian 2024 05 01) 120)) totMax
      assertEqual "Success count" 3 okC
      assertEqual "Success avg = (120 - 0)/3" 40.0 okAvg
      assertEqual "Fail count" 1 flC
      assertEqual "Fail avg = (60 - 60)/1" 0.0 flAvg
    other -> assertFailure ("Unexpected queryHistory result: " <> show other)

  histBounded <- queryHistoryBetween (Just VersionsEP)
                   (Just (UTCTime (fromGregorian 2024 05 01) 0))
                   (Just (UTCTime (fromGregorian 2024 05 01) 60))
  liftIO $ case histBounded of
    [(VersionsEP, (2, 30.0, _), (2, 30.0, _), (0, 0.0, Nothing))] -> pure ()
    other -> assertFailure ("Unexpected bounded VersionsEP history: " <> show other)

  -- 6. queryTableNonEmpty & migrateDB idempotency.
  emptyChanges <- queryTableNonEmpty bikeshareStationStatusChanges
  liftIO $ assertEqual "station_status_changes initially empty" False emptyChanges
  void migrateDB


-- | Verify that 'statusBetweenVisDedup' (SQL LAG/LEAD dedup + 14-column slim projection)
-- produces the exact same rows as Beam 'statusBetween' followed by Haskell-side
-- @StepAfter@ deduplication, on both real exported data and synthetic edge cases.
unit_statusBetweenVisDedupEquivalence :: IO ()
unit_statusBetweenVisDedupEquivalence = do
  -- 1. Real exported 24h dataset for station 7001.
  withTempDbM Silent initExported $ do
    let tStart = UTCTime (fromGregorian 2024 01 03) (timeOfDayToTime (TimeOfDay 0 0 0))
        tEnd   = UTCTime (fromGregorian 2024 01 04) (timeOfDayToTime (TimeOfDay 0 0 0))
    rawRows   <- statusBetween 7001 tStart tEnd
    dedupRows <- statusBetweenVisDedup 7001 tStart tEnd
    let expected = hsDedup (map beamToVisRow rawRows)
    liftIO $ do
      assertBool "Exported dataset should shrink meaningfully under dedup" (length dedupRows < length rawRows)
      assertEqual "SQL dedup matches Haskell dedup on exported 7001 data" expected dedupRows

  -- 2. Synthetic edge cases: 0 rows, 1 row, 2 identical rows, flat tail, state transitions,
  -- and duplicate last_reported across two info_reported revisions.
  withTempDbM Silent setupTestDatabase $ do
    let tInfo1 = UTCTime (fromGregorian 2024 06 01) 0
        tInfo2 = UTCTime (fromGregorian 2024 06 01) 300
        infoA  = manualStationInformation { AT.infoStationId = 7100, AT.infoName = "Dedup A" }
        infoB  = manualStationInformation { AT.infoStationId = 7100, AT.infoName = "Dedup B" }
        mkS t bikes docks efit =
          stationStatusFromSimple baseStatus (StationStatusSimple 7100 t 0 bikes 0 docks 0 bikes efit 0)
        t1 = UTCTime (fromGregorian 2024 06 01) 60
        t2 = UTCTime (fromGregorian 2024 06 01) 120
        t3 = UTCTime (fromGregorian 2024 06 01) 180
        t4 = UTCTime (fromGregorian 2024 06 01) 240
        t5 = UTCTime (fromGregorian 2024 06 01) 360
        t6 = UTCTime (fromGregorian 2024 06 01) 420
    void $ insertStationInformation [(tInfo1, infoA)]
    void $ insertStationStatus
      [ mkS t1 5 10 1 -- first (kept)
      , mkS t2 5 10 1 -- identical (dropped)
      , mkS t3 6  9 1 -- changed bikes/docks (kept)
      , mkS t4 6  9 2 -- changed efit only (kept)
      , mkS t5 6  9 2 -- identical middle (dropped when t6 exists)
      ]
    -- Insert second info revision and a second status at t5 (duplicate last_reported) plus flat tail t6.
    void $ insertStationInformation [(tInfo2, infoB)]
    void $ insertStationStatus
      [ mkS t5 6  9 2 -- duplicate last_reported with newer info_reported
      , mkS t6 6  9 2 -- flat tail (kept!)
      ]

    -- Empty window (0 rows)
    r0 <- statusBetweenVisDedup 7100 (UTCTime (fromGregorian 2024 05 01) 0) (UTCTime (fromGregorian 2024 05 02) 0)
    liftIO $ assertEqual "0 rows" [] r0

    -- Single-row window (1 row)
    r1 <- statusBetweenVisDedup 7100 t1 t1
    liftIO $ assertEqual "1 row" [t1] (map _ssvrLastReported r1)

    -- Two identical rows (both first and last kept)
    r2 <- statusBetweenVisDedup 7100 t1 t2
    liftIO $ assertEqual "2 identical rows kept" [t1, t2] (map _ssvrLastReported r2)

    -- Full window: t1 (first), t3 (change), t4 (efit change), t6 (flat tail); t2 & duplicate t5 dropped.
    rFull    <- statusBetweenVisDedup 7100 t1 t6
    rawFull  <- statusBetween 7100 t1 t6
    liftIO $ do
      assertEqual "Full window timestamps" [t1, t3, t4, t6] (map _ssvrLastReported rFull)
      assertEqual "SQL dedup matches Haskell dedup on synthetic edge cases" (hsDedup (map beamToVisRow rawFull)) rFull
  where
    initExported = setupTestDatabase >> initDBWithExportedDataDate (Just 7001) (fromGregorian 2024 01 03) (fromGregorian 2024 01 04)

    beamToVisRow :: StationStatus -> StationStatusVisRow
    beamToVisRow s = StationStatusVisRow
      { _ssvrLastReported    = s ^. statusLastReported
      , _ssvrIsCharging      = s ^. statusIsChargingStation
      , _ssvrBikesAvailable  = s ^. statusNumBikesAvailable
      , _ssvrBikesDisabled   = s ^. statusNumBikesDisabled
      , _ssvrDocksAvailable  = s ^. statusNumDocksAvailable
      , _ssvrDocksDisabled   = s ^. statusNumDocksDisabled
      , _ssvrAvailableBoost  = s ^. vehicleTypesAvailableBoost
      , _ssvrAvailableIconic = s ^. vehicleTypesAvailableIconic
      , _ssvrAvailableEfit   = s ^. vehicleTypesAvailableEfit
      , _ssvrAvailableEfitG5 = s ^. vehicleTypesAvailableEfitG5
      , _ssvrAvailableChloe  = s ^. vehicleTypesAvailableChloe
      , _ssvrAvailableCosmo  = s ^. vehicleTypesAvailableCosmo
      , _ssvrAvailableAstro  = s ^. vehicleTypesAvailableAstro
      , _ssvrAvailableMetro  = s ^. vehicleTypesAvailableMetro
      }

    sameState :: StationStatusVisRow -> StationStatusVisRow -> Bool
    sameState a b =
         _ssvrIsCharging      a == _ssvrIsCharging      b
      && _ssvrBikesAvailable  a == _ssvrBikesAvailable  b
      && _ssvrBikesDisabled   a == _ssvrBikesDisabled   b
      && _ssvrDocksAvailable  a == _ssvrDocksAvailable  b
      && _ssvrDocksDisabled   a == _ssvrDocksDisabled   b
      && _ssvrAvailableBoost  a == _ssvrAvailableBoost  b
      && _ssvrAvailableIconic a == _ssvrAvailableIconic b
      && _ssvrAvailableEfit   a == _ssvrAvailableEfit   b
      && _ssvrAvailableEfitG5 a == _ssvrAvailableEfitG5 b
      && _ssvrAvailableChloe  a == _ssvrAvailableChloe  b
      && _ssvrAvailableCosmo  a == _ssvrAvailableCosmo  b
      && _ssvrAvailableAstro  a == _ssvrAvailableAstro  b
      && _ssvrAvailableMetro  a == _ssvrAvailableMetro  b

    hsDedup :: [StationStatusVisRow] -> [StationStatusVisRow]
    hsDedup []       = []
    hsDedup [x]      = [x]
    hsDedup (x : xs) = x : go x xs
      where
        go _    []           = []
        go _    [lastEl]     = [lastEl]
        go prev (cur : rest)
          | sameState prev cur = go prev rest
          | otherwise          = cur : go cur rest

unit_queryLatestSystemInfoOrdersChangePoints :: IO ()
unit_queryLatestSystemInfoOrdersChangePoints = withTempDbM Silent setupTestDatabase $ do
  forM_ shuffledSamples $ \(t, (st, me, eb)) ->
    void $ insertSystemInformation t (mkSysInfo st me eb)

  bounded <- queryLatestSystemInfo (Just t0) (Just t7)
  boundedWithTail <- queryLatestSystemInfo (Just t0) (Just t8)
  unbounded <- queryLatestSystemInfo Nothing Nothing
  emptyWindow <- queryLatestSystemInfo (Just t8) (Just tBefore)

  liftIO $ do
    assertEqual "bounded window keeps chronological first, changes (including revisits), and final row"
      expectedWindow (map countTuple bounded)
    assertEqual "flat tail at window end is preserved so step-after reaches end bound"
      (expectedWindow ++ [flatten p8]) (map countTuple boundedWithTail)
    assertEqual "unbounded query also returns chronological change points"
      expectedAll (map countTuple unbounded)
    assertEqual "empty window returns no rows" [] (map countTuple emptyWindow)
  where
    tBase = UTCTime (fromGregorian 2026 12 6) 0
    atHour h = addUTCTime (h * 3600) tBase
    tBefore = atHour 0
    t0      = atHour 24
    t1      = atHour 30
    t2      = atHour 36
    t3      = atHour 48
    t4      = atHour 72
    t5      = atHour 84
    t6      = atHour 96
    t7      = atHour 132
    t8      = atHour 144
    tAfter  = atHour 192

    pBefore = (tBefore, (1078, 8456, 2817))
    p0      = (t0,      (1079, 8456, 2817))
    p1      = (t1,      (1080, 8456, 2817))
    p2      = (t2,      (1079, 8456, 2817))
    p3      = (t3,      (1079, 8456, 2817))
    p4      = (t4,      (1080, 8456, 2817))
    p5      = (t5,      (1079, 8456, 2816))
    p6      = (t6,      (1080, 8456, 2816))
    p7      = (t7,      (1081, 8456, 2816))
    p8      = (t8,      (1081, 8456, 2816))
    pAfter  = (tAfter,  (1082, 8456, 2816))

    shuffledSamples = [pBefore, p4, p0, p7, p2, pAfter, p1, p6, p3, p8, p5]
    expectedWindow  = map flatten [p0, p1, p2, p4, p5, p6, p7]
    expectedAll     = flatten pBefore : expectedWindow ++ [flatten pAfter]

    flatten (t, (st, me, eb)) = (t, st, me, eb)
    countTuple :: SystemInformationCount -> (UTCTime, Int32, Int32, Int32)
    countTuple r =
      ( _sysInfKeyReported (_sysInfCntKey r)
      , _sysInfCntStationCount r
      , _sysInfCntMechanicalCount r
      , _sysInfCntEbikeCount r
      )

    mkSysInfo :: Int32 -> Int32 -> Int32 -> SysInfo.SystemInformation
    mkSysInfo st me eb = SysInfo.SystemInformation
      { SysInfo._sysInfStationCount         = fromIntegral st
      , SysInfo._sysInfVehicleCount         = SysInfo.SystemInformationVehicleCount (fromIntegral me) (fromIntegral eb)
      , SysInfo._sysInfBuildHash            = "hash"
      , SysInfo._sysInfBuildLabel           = "label"
      , SysInfo._sysInfBuildNumber          = "1"
      , SysInfo._sysInfBuildVersion         = "1"
      , SysInfo._sysInfLanguage             = "en"
      , SysInfo._sysInfMobileHeadVersion    = 1
      , SysInfo._sysInfMobileMinSuppVersion = 1
      , SysInfo._sysInfName                 = "bike_share_toronto"
      , SysInfo._sysInfSysId                = "bike_share_toronto"
      , SysInfo._sysInfTimeZone             = "America/Toronto"
      }
