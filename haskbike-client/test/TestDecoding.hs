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

-- | Assert that a malformed payload returns a parse error instead of an exception.
assertDecodeLeft :: forall a. (FromJSON a, Show a) => a -> BL.ByteString -> Assertion
assertDecodeLeft (_ :: a) raw =
  case eitherDecode raw :: Either String a of
    Left _      -> return ()
    Right value -> assertFailure $ "Expected decode failure, got: " ++ show value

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
  , malformedApiVersion
  , malformedStationIdInformation
  , malformedStationIdStatus
  , malformedMobileHeadVersion
  , malformedMobileMinSuppVersion
  , stationStatus
  , stationStatusStringRoundtrip
  , systemInformation
  , systemRegions
  , systemPricingPlans
  ]

versions, vehicleTypes, vehicleTypeRoundtrip, stationInformation, stationInformationMissingRentalMethods, stationInformationMissingPhysicalConfiguration, stationInformationMissingAltitude, malformedApiVersion, malformedStationIdInformation, malformedStationIdStatus, malformedMobileHeadVersion, malformedMobileMinSuppVersion, stationStatus, stationStatusStringRoundtrip, systemInformation, systemRegions, systemPricingPlans :: TestTree

versions                               = testCase "Decode versions"             (buildTestCase (undefined :: ResponseWrapper [APIVersion])         "gbfs_versions.json")
vehicleTypes                           = testCase "Decode vehicle types"        (buildTestCase (undefined :: ResponseWrapper [VehicleTypeFull])    "vehicle_types.json")
stationInformation                     = testCase "Decode station information"  (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information.json")
stationInformationMissingRentalMethods = testCase "Decode station information (missing rental methods)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_rental_methods.json")
stationInformationMissingPhysicalConfiguration = testCase "Decode station information (missing physical configuration)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_physical_configuration.json")

stationInformationMissingAltitude = testCase "Decode station information (missing altitude)" $
  case eitherDecode (fromStrict (Maybe.fromMaybe "" $ lookupJson "station_information_missing_altitude.json"))
         :: Either String (ResponseWrapper [StationInformation]) of
    Left err -> assertFailure $ "Error parsing: " ++ err
    Right (ResponseWrapper { _respData = [station] }) ->
      assertEqual "missing altitude decodes to Nothing" Nothing (infoAltitude station)
    Right _ -> assertFailure "Expected exactly one station"

malformedApiVersion = testCase "Malformed API version returns Left" $
  assertDecodeLeft (undefined :: ResponseWrapper [APIVersion])
    "{\"last_updated\":1694211221,\"ttl\":13,\"version\":\"2.3\",\"data\":{\"versions\":[{\"version\":\"bad\",\"url\":\"https://example.com\"}]}}"

malformedStationIdInformation = testCase "Malformed station_id in station information returns Left" $
  assertDecodeLeft (undefined :: ResponseWrapper [StationInformation])
    "{\"last_updated\":1694211235,\"ttl\":10,\"version\":\"2.3\",\"data\":{\"stations\":[{\"station_id\":\"bad\",\"name\":\"Test\",\"lat\":43.0,\"lon\":-79.0,\"altitude\":0.0,\"capacity\":1,\"is_charging_station\":false,\"is_virtual_station\":false,\"groups\":[],\"obcn\":\"\",\"nearby_distance\":500.0,\"_bluetooth_id\":\"\",\"_ride_code_support\":true,\"rental_uris\":{}}]}}"

malformedStationIdStatus = testCase "Malformed station_id in station status returns Left" $
  assertDecodeLeft (undefined :: ResponseWrapper [StationStatus])
    "{\"last_updated\":1694211395,\"ttl\":36,\"version\":\"2.3\",\"data\":{\"stations\":[{\"station_id\":\"bad\",\"num_bikes_available\":0,\"num_bikes_disabled\":0,\"num_docks_available\":0,\"num_docks_disabled\":0,\"is_charging_station\":false,\"status\":\"IN_SERVICE\",\"is_installed\":true,\"is_renting\":true,\"is_returning\":true,\"vehicle_docks_available\":[],\"vehicle_types_available\":[]}]}}"

malformedMobileHeadVersion = testCase "Malformed mobile head version returns Left" $
  assertDecodeLeft (undefined :: ResponseWrapper SystemInformation)
    "{\"last_updated\":1701217248,\"ttl\":33,\"version\":\"2.3\",\"data\":{\"_station_count\":1,\"_vehicle_count\":{\"_ebike_count\":0,\"_mechanical_count\":1},\"build_hash\":\"abc\",\"build_label\":\"2023-11-17\",\"build_number\":\"1\",\"build_version\":\"2023.1\",\"language\":\"en\",\"mobile_head_version\":\"bad\",\"mobile_minimum_supported_version\":\"1\",\"name\":\"test\",\"system_id\":\"test\",\"timezone\":\"America/Toronto\"}}"

malformedMobileMinSuppVersion = testCase "Malformed mobile minimum supported version returns Left" $
  assertDecodeLeft (undefined :: ResponseWrapper SystemInformation)
    "{\"last_updated\":1701217248,\"ttl\":33,\"version\":\"2.3\",\"data\":{\"_station_count\":1,\"_vehicle_count\":{\"_ebike_count\":0,\"_mechanical_count\":1},\"build_hash\":\"abc\",\"build_label\":\"2023-11-17\",\"build_number\":\"1\",\"build_version\":\"2023.1\",\"language\":\"en\",\"mobile_head_version\":\"2\",\"mobile_minimum_supported_version\":\"bad\",\"name\":\"test\",\"system_id\":\"test\",\"timezone\":\"America/Toronto\"}}"
stationStatus                          = testCase "Decode station status"       (buildTestCase (undefined :: ResponseWrapper [StationStatus])      "station_status.json")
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
