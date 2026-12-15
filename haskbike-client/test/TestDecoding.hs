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

-- | Test decoding of JSON files.

tests :: TestTree
tests = testGroup "Decoding tests"
  [ versions
  , vehicleTypes
  , vehicleTypeRoundtrip
  , stationInformation
  , stationInformationMissingRentalMethods
  , stationInformationMissingPhysicalConfiguration
  , stationStatus
  , stationStatusStringRoundtrip
  , systemInformation
  , systemRegions
  , systemPricingPlans
  ]

versions, vehicleTypes, vehicleTypeRoundtrip, stationInformation, stationInformationMissingRentalMethods, stationInformationMissingPhysicalConfiguration, stationStatus, stationStatusStringRoundtrip, systemInformation, systemRegions, systemPricingPlans :: TestTree

versions                               = testCase "Decode versions"             (buildTestCase (undefined :: ResponseWrapper [APIVersion])         "gbfs_versions.json")
vehicleTypes                           = testCase "Decode vehicle types"        (buildTestCase (undefined :: ResponseWrapper [VehicleTypeFull])    "vehicle_types.json")
stationInformation                     = testCase "Decode station information"  (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information.json")
stationInformationMissingRentalMethods = testCase "Decode station information (missing rental methods)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_rental_methods.json")
stationInformationMissingPhysicalConfiguration = testCase "Decode station information (missing physical configuration)"
                                                                                (buildTestCase (undefined :: ResponseWrapper [StationInformation]) "station_information_missing_physical_configuration.json")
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
