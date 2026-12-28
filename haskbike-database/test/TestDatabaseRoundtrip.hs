-- |

module TestDatabaseRoundtrip
     ( unit_dockingEventsExcludeTrailer
     , unit_migrateDBRestoresExtraCatalogObjects
     , unit_roundtripStationInformation
     , unit_roundtripStationStatusStrings
     , unit_roundtripStationStatusVehicleTypes
     , unit_upgradeV006ToV007
     ) where

import           Control.Lens                                ( (^.) )
import           Control.Monad                               ( forM_, void )

import           Data.List                                   ( sortOn )
import qualified Data.Map                                    as Map
import           Data.Time                                   ( UTCTime (..), fromGregorian, timeOfDayToTime )

import           Database.PostgreSQL.Simple                  ( execute_, query_ )

import           Haskbike.API.ResponseWrapper
import qualified Haskbike.API.StationInformation             as AT
import qualified Haskbike.API.StationStatus                  as AT
import qualified Haskbike.API.VehicleType                    as AT
import           Haskbike.Database.BikeShare                 ( migrateDB )
import           Haskbike.Database.EventCounts               ( AvailabilityCountVariation (..), allBikeEvents,
                                                               metroBaseEvents, sumEvents, trailerEvents )
import           Haskbike.Database.Operations
import qualified Haskbike.Database.Schema.V006.Migrations    as V006
import           Haskbike.Database.StatusVariationQuery      ( StatusVariationQuery (..) )
import qualified Haskbike.Database.Tables.StationInformation as DB
import           Haskbike.Database.Tables.StationStatus      ( fromBeamStationStatusToJSON, vehicleTypesAvailableAstro,
                                                               vehicleTypesAvailableBoost, vehicleTypesAvailableChloe,
                                                               vehicleTypesAvailableCosmo, vehicleTypesAvailableEfit,
                                                               vehicleTypesAvailableEfitG5, vehicleTypesAvailableIconic,
                                                               vehicleTypesAvailableMetro,
                                                               vehicleTypesAvailableMetroBase,
                                                               vehicleTypesAvailableMetroConnected,
                                                               vehicleTypesAvailableTrailer )
import           Haskbike.Database.Test.Utils
import           Haskbike.Effects.Database                   ( withDbConnection )

import           Test.Tasty.HUnit

import           UnliftIO


unit_roundtripStationInformation :: IO ()
unit_roundtripStationInformation = withTempDbM Silent setupTestDatabase $ do
  infoResp <- liftIO $ getDecodedFileInformation "test/json/station_information-8.json"

  (selected, updated, inserted) <- insertStationInformation' (map (_respLastUpdated infoResp, ) (_respData infoResp))

  liftIO $ assertEqual "Number of selected station information records" 0   (length selected)
  liftIO $ assertEqual "Number of updated  station information records" 0   (length updated)
  liftIO $ assertEqual "Number of inserted station information records" 732 (length inserted)

  let insertedJson = map DB.fromBeamStationInformationToJSON inserted

  let diff = Map.difference (apiMap (_respData infoResp)) (apiMap insertedJson)

  liftIO $ assertEqual "No difference between length of API map and DB map" 0 ((length . Map.elems) diff)

  let intersected = Map.intersection (apiMap insertedJson) ((apiMap . _respData) infoResp)
  liftIO $ assertEqual "Station information intersection length" 732 (length intersected)

  -- Zip inserted data and API data together and assert each element is equal; done per-element to make errors readable.
  forM_ (zip (sortOn AT.infoStationId insertedJson) ((sortOn AT.infoStationId . _respData) infoResp)) $ \(ins, api) ->
    liftIO $ assertEqual "Station information encoding roundtrip" api ins

apiMap :: [AT.StationInformation] -> Map.Map Int AT.StationInformation
apiMap = Map.fromList . map (\inf -> (AT.infoStationId inf, inf))


-- | Insert a status with non-zero counts for every known vehicle type and
-- assert each count is preserved through the DB roundtrip. Catches schema
-- regressions where a column is missing, mis-named, or wired to the wrong field.
unit_roundtripStationStatusVehicleTypes :: IO ()
unit_roundtripStationStatusVehicleTypes = withTempDbM Silent setupTestDatabase $ do
  infoResp <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  void $ insertStationInformation (map (_respLastUpdated infoResp, ) (_respData infoResp))

  -- Pick the first station so the status FK resolves.
  let stationId :: Int = AT.infoStationId (head (_respData infoResp))
      vtaCounts =
        [ (AT.Boost,          1)
        , (AT.Iconic,         2)
        , (AT.EFit,           3)
        , (AT.EFitG5,         4)
        , (AT.CHLOE,          5)
        , (AT.Cosmo,          6)
        , (AT.Astro,          7)
        , (AT.Metro,          8)
        , (AT.MetroBase,      9)
        , (AT.MetroConnected, 10)
        , (AT.Trailer,        11)
        ]
      apiStatus = sampleStatus stationId vtaCounts

  inserted <- insertStationStatus [apiStatus]
  liftIO $ assertEqual "Inserted status row count" 1 (length inserted)

  let beamRow      = head inserted
      readBack vta = beamRow ^. vta
  liftIO $ do
    assertEqual "Boost count preserved"           1  (fromIntegral (readBack vehicleTypesAvailableBoost))
    assertEqual "Iconic count preserved"          2  (fromIntegral (readBack vehicleTypesAvailableIconic))
    assertEqual "EFit count preserved"            3  (fromIntegral (readBack vehicleTypesAvailableEfit))
    assertEqual "EFitG5 count preserved"          4  (fromIntegral (readBack vehicleTypesAvailableEfitG5))
    assertEqual "CHLOE count preserved"           5  (fromIntegral (readBack vehicleTypesAvailableChloe))
    assertEqual "Cosmo count preserved"           6  (fromIntegral (readBack vehicleTypesAvailableCosmo))
    assertEqual "Astro count preserved"           7  (fromIntegral (readBack vehicleTypesAvailableAstro))
    assertEqual "Metro count preserved"           8  (fromIntegral (readBack vehicleTypesAvailableMetro))
    assertEqual "MetroBase count preserved"       9  (fromIntegral (readBack vehicleTypesAvailableMetroBase))
    assertEqual "MetroConnected count preserved"  10 (fromIntegral (readBack vehicleTypesAvailableMetroConnected))
    assertEqual "Trailer count preserved"         11 (fromIntegral (readBack vehicleTypesAvailableTrailer))

  -- Beam → API roundtrip must include every type with the same count.
  let apiRoundtrip = fromBeamStationStatusToJSON beamRow
      lookupCount vt = maybe 0 AT.vehicleTypeCnt (Map.lookup vt (AT._statusVehicleTypesAvailable apiRoundtrip))
  liftIO $ forM_ vtaCounts $ \(vt, expected) ->
    assertEqual ("API roundtrip count for " <> show vt) expected (lookupCount vt)


-- | Every 'AT.StationStatusString' constructor (including 'AT.NotInService') must roundtrip through Postgres.
unit_roundtripStationStatusStrings :: IO ()
unit_roundtripStationStatusStrings = withTempDbM Silent setupTestDatabase $ do
  infoResp <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  void $ insertStationInformation (map (_respLastUpdated infoResp, ) (_respData infoResp))

  let stationId :: Int = AT.infoStationId (head (_respData infoResp))
      allStatuses = [minBound..maxBound :: AT.StationStatusString]
      apiStatuses =
        [ (sampleStatus stationId [])
            { AT._statusStatus       = st
            , AT._statusLastReported = Just (read ("2026-01-01 00:0" <> show idx <> ":00 UTC"))
            }
        | (idx :: Int, st) <- zip [0..] allStatuses
        ]

  inserted <- insertStationStatus apiStatuses
  liftIO $ assertEqual "Inserted status row count" (length allStatuses) (length inserted)

  let roundtripped = map (AT._statusStatus . fromBeamStationStatusToJSON) (sortOn (AT._statusLastReported . fromBeamStationStatusToJSON) inserted)
  liftIO $ assertEqual "All StationStatusString values preserved" allStatuses roundtripped


-- | Verify sequential migration from V006 to V007 adds metro_base, metro_connected, and trailer
-- columns with default 0 on existing rows and supports inserting V007 rows afterward.
unit_upgradeV006ToV007 :: IO ()
unit_upgradeV006ToV007 = withTempDbM Silent V006.migrateDB $ do
  infoResp <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  void $ insertStationInformation (map (_respLastUpdated infoResp, ) (_respData infoResp))
  let stationId :: Int = AT.infoStationId (head (_respData infoResp))

  -- Insert a legacy V006 station_status row (no metro_base, metro_connected, trailer columns yet).
  void $ withDbConnection $ \conn ->
    execute_ conn
      "INSERT INTO station_status (info_station_id, info_reported, station_id, last_reported, num_bikes_available, num_bikes_disabled, num_docks_available, num_docks_disabled, is_charging_station, status, is_installed, is_renting, is_returning, vehicle_docks_available, vehicle_types_available_boost, vehicle_types_available_iconic, vehicle_types_available_efit, vehicle_types_available_efit_g5, vehicle_types_available_chloe, vehicle_types_available_cosmo, vehicle_types_available_astro, vehicle_types_available_metro) \
      \SELECT station_id, reported, station_id, '2026-01-01 00:00:00+00', 5, 0, 10, 0, true, 'IN_SERVICE', true, true, true, 10, 0, 5, 0, 0, 0, 0, 0, 0 FROM station_information LIMIT 1"

  -- Apply V007 sequentially on top of V006.
  void migrateDB

  -- Existing row reads back with 0 for the new columns.
  legacyRows <- queryStationStatus Nothing
  liftIO $ assertEqual "Existing V006 row survived V007 upgrade" 1 (length legacyRows)
  let (_, legacyStatus) = head legacyRows
  liftIO $ do
    assertEqual "Legacy row defaults metro_base to 0"      0 (legacyStatus ^. vehicleTypesAvailableMetroBase)
    assertEqual "Legacy row defaults metro_connected to 0" 0 (legacyStatus ^. vehicleTypesAvailableMetroConnected)
    assertEqual "Legacy row defaults trailer to 0"         0 (legacyStatus ^. vehicleTypesAvailableTrailer)

  -- New V007 status row with non-zero MetroBase, MetroConnected, Trailer inserts and roundtrips cleanly.
  let v7Status = (sampleStatus stationId [(AT.MetroBase, 2), (AT.MetroConnected, 3), (AT.Trailer, 4)])
        { AT._statusLastReported = Just (UTCTime (fromGregorian 2026 01 02) (timeOfDayToTime (read "00:00:00"))) }
  inserted <- insertStationStatus [v7Status]
  liftIO $ assertEqual "Inserted V007 status row" 1 (length inserted)
  let newRow = head inserted
  liftIO $ do
    assertEqual "V007 metro_base stored"      2 (newRow ^. vehicleTypesAvailableMetroBase)
    assertEqual "V007 metro_connected stored" 3 (newRow ^. vehicleTypesAvailableMetroConnected)
    assertEqual "V007 trailer stored"         4 (newRow ^. vehicleTypesAvailableTrailer)


unit_migrateDBRestoresExtraCatalogObjects :: IO ()
unit_migrateDBRestoresExtraCatalogObjects = withTempDbM Silent migrateDB $ do
  void migrateDB

  constraints <- withDbConnection $ \conn ->
    query_ conn
      "SELECT conname::text, conrelid::regclass::text, contype::text, pg_get_constraintdef(oid)::text \
      \FROM pg_constraint \
      \WHERE conname IN ('fk_station_information', 'fk_station_lookup') \
      \ORDER BY conname" :: IO [(String, String, String, String)]
  liftIO $ assertEqual "Extra foreign key constraints"
    [ ( "fk_station_information"
      , "station_status"
      , "f"
      , "FOREIGN KEY (info_station_id, info_reported) REFERENCES station_information(station_id, reported) ON UPDATE CASCADE"
      )
    , ( "fk_station_lookup"
      , "station_lookup"
      , "f"
      , "FOREIGN KEY (info_station_id, info_reported, status_last_reported) REFERENCES station_status(info_station_id, info_reported, last_reported) ON UPDATE CASCADE"
      )
    ]
    constraints

  indexes <- withDbConnection $ \conn ->
    query_ conn
      "SELECT tablename::text, indexdef::text \
      \FROM pg_indexes \
      \WHERE schemaname = 'public' \
      \AND indexname = 'queries_endpoint_time_desc_idx'" :: IO [(String, String)]
  liftIO $ assertEqual "Extra query log index"
    [ ( "queries"
      , "CREATE INDEX queries_endpoint_time_desc_idx ON public.queries USING btree (endpoint, \"time\" DESC)"
      )
    ]
    indexes


-- | Verify 'allBikeEvents' counts MetroBase/MetroConnected bicycles and excludes Trailer events.
unit_dockingEventsExcludeTrailer :: IO ()
unit_dockingEventsExcludeTrailer = withTempDbM Silent setupTestDatabase $ do
  infoResp <- liftIO $ getDecodedFileInformation "test/json/station_information-1.json"
  void $ insertStationInformation (map (_respLastUpdated infoResp, ) (_respData infoResp))
  let stationId :: Int = AT.infoStationId (head (_respData infoResp))
      t1 = UTCTime (fromGregorian 2026 01 01) (timeOfDayToTime (read "00:01:00"))
      t2 = UTCTime (fromGregorian 2026 01 01) (timeOfDayToTime (read "00:02:00"))
      s1 = (sampleStatus stationId [(AT.Iconic, 2), (AT.MetroBase, 3), (AT.Trailer, 1)]) { AT._statusLastReported = Just t1 }
      s2 = (sampleStatus stationId [(AT.Iconic, 3), (AT.MetroBase, 1), (AT.Trailer, 4)]) { AT._statusLastReported = Just t2 }
  void $ insertStationStatus [s1, s2]

  events <- queryDockingEventsCount (StatusVariationQuery (Just (fromIntegral stationId)) [])
  liftIO $ do
    -- Bikes: Iconic +1 docking, MetroBase -2 undocking. Trailer (+3 docking) must be excluded from allBikeEvents.
    assertEqual "allBikeEvents dockings excludes trailer"   1 (abs (sumEvents Docking   (allBikeEvents events)))
    assertEqual "allBikeEvents undockings includes metro_base" 2 (abs (sumEvents Undocking (allBikeEvents events)))
    assertEqual "metroBaseEvents undockings"                2 (abs (sumEvents Undocking (metroBaseEvents events)))
    assertEqual "trailerEvents dockings tracked separately" 3 (abs (sumEvents Docking   (trailerEvents events)))


-- | Build an 'AT.StationStatus' for a given station, with the supplied vehicle-type counts.
sampleStatus :: Int -> [(AT.TorontoVehicleType, Int)] -> AT.StationStatus
sampleStatus sid vtaCounts =
  AT.StationStatus
    { AT._statusStationId             = sid
    , AT._statusNumBikesAvailable     = sum (map snd vtaCounts)
    , AT._statusNumBikesDisabled      = 0
    , AT._statusNumDocksAvailable     = 0
    , AT._statusNumDocksDisabled      = 0
    , AT._statusLastReported          = Just (read "2026-01-01 00:00:00 UTC")
    , AT._statusIsChargingStation     = True
    , AT._statusStatus                = AT.InService
    , AT._statusIsInstalled           = True
    , AT._statusIsRenting             = True
    , AT._statusIsReturning           = True
    , AT._statusTraffic               = Nothing
    , AT._statusVehicleDocksAvailable = []
    , AT._statusVehicleTypesAvailable =
        Map.fromList [ (vt, AT.VehicleType vt cnt) | (vt, cnt) <- vtaCounts ]
    }
