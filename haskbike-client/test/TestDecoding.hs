module TestDecoding
     ( tests
     ) where

import           Control.Monad                   ( forM_ )

import           Data.Aeson                      ( FromJSON, eitherDecode, encode )
import qualified Data.ByteString                 as B
import           Data.ByteString.Lazy            ( fromStrict )
import qualified Data.ByteString.Lazy            as BL
import qualified Data.Maybe                      as Maybe

import           Haskbike.API.APIVersion
import           Haskbike.API.ResponseWrapper
import           Haskbike.API.StationInformation
import           Haskbike.API.StationStatus
import           Haskbike.API.SystemInformation
import           Haskbike.API.SystemPricingPlan
import           Haskbike.API.SystemRegion
import           Haskbike.API.VehicleTypeFull

import           Test.Tasty
import           Test.Tasty.HUnit

import           Utils


-- | Decode a ByteString into a value.
decodeByteString :: FromJSON a => BL.ByteString -> Either String a
decodeByteString = eitherDecode

-- | Test parsing of a ByteString.
testParse :: forall a. FromJSON a => a -> B.ByteString -> IO ()
testParse (_ :: a) bs = do
    result :: Either String a <- return $ decodeByteString $ fromStrict bs
    case result of
        Left err -> assertFailure $ "Error parsing: " ++ err
        Right _  -> return ()

-- | Create a test case.
buildTestCase :: FromJSON a => a -> String -> IO ()
buildTestCase (_ :: a) file = testParse (undefined :: a) (Maybe.fromMaybe "" $ lookupJson file)

decodeFixture :: FromJSON a => a -> String -> IO a
decodeFixture (_ :: a) file =
  case Maybe.fromMaybe "" (lookupJson file) of
    ""    -> assertFailure $ "Missing test fixture: " ++ file
    bytes -> either assertFailure return (decodeByteString (fromStrict bytes))

-- | Test decoding of JSON files.

tests :: TestTree
tests = testGroup "Decoding tests"
  [ versions
  , vehicleTypes
  , vehicleTypeRoundtrip
  , stationInformation
  , stationInformationMissingRentalMethods
  , stationInformationMissingPhysicalConfiguration
  , stationInformationMissingAltitude
  , stationInformationInvalidAltitude
  , stationStatus
  , stationStatusMissingIsChargingStation
  , stationStatusInvalidIsChargingStation
  , stationStatusIsChargingStationRoundtrip
  , stationStatusStringRoundtrip
  , systemInformation
  , systemRegions
  , systemPricingPlans
  ]

versions, vehicleTypes, vehicleTypeRoundtrip, stationInformation, stationInformationMissingRentalMethods, stationInformationMissingPhysicalConfiguration, stationInformationMissingAltitude, stationInformationInvalidAltitude, stationStatus, stationStatusMissingIsChargingStation, stationStatusInvalidIsChargingStation, stationStatusIsChargingStationRoundtrip, stationStatusStringRoundtrip, systemInformation, systemRegions, systemPricingPlans :: TestTree

versions                               = testCase "Decode versions"             (buildTestCase (undefined :: ResponseWrapper [APIVersion])         "gbfs_versions.json")
vehicleTypes                           = testCase "Decode vehicle types"        (buildTestCase (undefined :: ResponseWrapper [VehicleTypeFull])    "vehicle_types.json")
stationInformation                     = testCase "Decode station information"  (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information.json")
stationInformationMissingRentalMethods = testCase "Decode station information (missing rental methods)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_rental_methods.json")
stationInformationMissingPhysicalConfiguration = testCase "Decode station information (missing physical configuration)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_physical_configuration.json")
stationInformationMissingAltitude = testCase "Decode station information (missing/null/zero/nonzero altitude)" $ do
  payload <- decodeFixture (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_altitude.json"
  assertEqual "altitude decodes absent and null to Nothing, numbers to Just"
    [Nothing, Nothing, Just 0.0, Just 102.08]
    (map infoAltitude (respStations payload))
  where
    respStations = _respData

stationInformationInvalidAltitude = testCase "Reject station information with non-numeric altitude" $
  case lookupJson "station_information_invalid_altitude.json" of
    Nothing    -> assertFailure "Missing test fixture: station_information_invalid_altitude.json"
    Just bytes ->
      case decodeByteString (fromStrict bytes) :: Either String (ResponseWrapper [StationInformation]) of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected non-numeric altitude to fail decoding"

stationStatus = testCase "Decode station status"       (buildTestCase (undefined :: ResponseWrapper [StationStatus])      "station_status.json")
stationStatusMissingIsChargingStation = testCase "Decode station status (missing/null/true/false is_charging_station)" $ do
  payload <- decodeFixture (undefined :: ResponseWrapper [StationStatus]) "station_status_missing_is_charging_station.json"
  assertEqual "is_charging_station decodes absent/null to Nothing, booleans to Just"
    [Nothing, Nothing, Just True, Just False]
    (map _statusIsChargingStation (_respData payload))

stationStatusInvalidIsChargingStation = testCase "Reject station status with non-boolean is_charging_station" $
  case lookupJson "station_status_invalid_is_charging_station.json" of
    Nothing    -> assertFailure "Missing test fixture: station_status_invalid_is_charging_station.json"
    Just bytes ->
      case decodeByteString (fromStrict bytes) :: Either String (ResponseWrapper [StationStatus]) of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected non-boolean is_charging_station to fail decoding"

stationStatusIsChargingStationRoundtrip = testCase "StationStatus is_charging_station JSON roundtrip" $ do
  payload <- decodeFixture (undefined :: ResponseWrapper [StationStatus]) "station_status.json"
  let base = head (_respData payload)
  forM_ [Nothing, Just True, Just False] $ \charging ->
    let status = base { _statusIsChargingStation = charging }
    in case eitherDecode (encode status) of
      Left err      -> assertFailure $ "Failed to decode charging=" ++ show charging ++ ": " ++ err
      Right decoded -> assertEqual ("Roundtrip for charging=" ++ show charging) status decoded
systemRegions                          = testCase "Decode system regions"       (buildTestCase (undefined :: ResponseWrapper [SystemRegion])       "system_regions.json")
systemInformation                      = testCase "Decode system information"   (buildTestCase (undefined :: ResponseWrapper SystemInformation)    "system_information.json")
systemPricingPlans                     = testCase "Decode system pricing plans" (buildTestCase (undefined :: ResponseWrapper [SystemPricingPlan])  "system_pricing_plans.json")

-- | Every 'TorontoVehicleType' constructor must roundtrip through ToJSON/FromJSON.
-- Uses [minBound..maxBound] so adding a constructor without updating the JSON
-- instances will surface here rather than as a live-API decode failure.
vehicleTypeRoundtrip = testCase "TorontoVehicleType roundtrip (all constructors)" $
  forM_ [minBound..maxBound :: TorontoVehicleType] $ \vt -> do
    case eitherDecode (encode vt) of
      Left err      -> assertFailure $ "Failed to decode " ++ show vt ++ ": " ++ err
      Right decoded -> assertEqual ("Roundtrip for " ++ show vt) vt decoded
    assertEqual ("Read/Show roundtrip for " ++ show vt) vt (read (show vt))

stationStatusStringRoundtrip = testCase "StationStatusString JSON and Read/Show roundtrip (all constructors)" $
  forM_ [minBound..maxBound :: StationStatusString] $ \st -> do
    case eitherDecode (encode st) of
      Left err      -> assertFailure $ "Failed to decode " ++ show st ++ ": " ++ err
      Right decoded -> assertEqual ("JSON roundtrip for " ++ show st) st decoded
    assertEqual ("Read/Show roundtrip for " ++ show st) st (read (show st))
