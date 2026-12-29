{-# LANGUAGE OverloadedStrings #-}

-- | Direct, low-allocation 'Aeson.Encoding' serializers and pre-encoded JSON
-- wrapper for hot API endpoints.
--
-- Eliminates intermediate 'Aeson.Value' ('KeyMap' + 'Scientific') construction,
-- intermediate @AT.StationInformation@ / @AT.StationStatus@ conversions, and
-- per-station @Map.fromList@ + @show@ allocations while preserving 100%
-- schema-equivalent JSON output.
module Haskbike.Server.Data.FastJSON
     ( FastChargingEvent (..)
     , FastDockingEventsCount (..)
     , FastEmptyFullRecord (..)
     , FastStatusFactor (..)
     , FastStatusIntegral (..)
     , PreEncodedJSON (..)
     , encodeBeamStationInformation
     , encodeBeamStationStatus
     , encodeChargingEvent
     , encodeDockingEventsCount
     , encodeEmptyFull
     , encodeEmptyFullRecord
     , encodePreEncodedList
     , encodeStatusFactor
     , encodeStatusIntegral
     ) where

import           Data.Aeson                                  ( Encoding, ToJSON (..), Value (Null), decode, pairs,
                                                               (.=) )
import qualified Data.Aeson.Encoding                         as E
import           Data.Aeson.Encoding.Internal                ( unsafeToEncoding )
import qualified Data.ByteString.Builder                     as BB
import qualified Data.ByteString.Lazy                        as BL
import           Data.Int                                    ( Int32 )
import           Data.Maybe                                  ( fromMaybe )
import qualified Data.Text                                   as T
import           Data.Time.Extras                            ( utcToPosix )
import qualified Data.Vector                                 as Vector

import qualified Haskbike.API.StationInformation             as AT
import qualified Haskbike.API.StationStatus                  as AT
import qualified Haskbike.API.VehicleType                    as AT
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Operations.Factors
import qualified Haskbike.Database.Tables.StationInformation as DB
import qualified Haskbike.Database.Tables.StationOccupancy   as DB
import qualified Haskbike.Database.Tables.StationStatus      as DB

import           TextShow                                    ( showt )


-- | Pre-encoded JSON payload that streams directly to Warp without re-encoding.
newtype PreEncodedJSON = PreEncodedJSON
  { unPreEncodedJSON :: BL.ByteString
  } deriving (Eq, Show)

instance ToJSON PreEncodedJSON where
  toEncoding (PreEncodedJSON bs) = unsafeToEncoding (BB.lazyByteString bs)
  toJSON     (PreEncodedJSON bs) = fromMaybe Null (decode bs)

-- | Encode a list directly into a 'PreEncodedJSON' lazy 'BL.ByteString' via
-- a custom element 'Encoding' function (zero intermediate 'Value' AST).
encodePreEncodedList :: (a -> Encoding) -> [a] -> PreEncodedJSON
encodePreEncodedList f = PreEncodedJSON . E.encodingToLazyByteString . E.list f


-- * Direct Beam encoders (zero intermediate AT.* / Map.fromList / Value AST)

-- | Pre-allocated constant JSON array of all 11 vehicle type IDs used in
-- @vehicle_docks_available@.
vehicleTypeIdTextsEncoding :: Encoding
vehicleTypeIdTextsEncoding =
  E.list E.text
    [ "BOOST"
    , "ICONIC"
    , "EFIT"
    , "EFIT G5"
    , "CHLOE"
    , "COSMO"
    , "ASTRO"
    , "METRO"
    , "METRO_BASE"
    , "METRO_CONNECTED"
    , "TRAILER"
    ]
{-# NOINLINE vehicleTypeIdTextsEncoding #-}

physicalConfigText :: AT.PhysicalConfiguration -> T.Text
physicalConfigText AT.ElectricBikeStation = "ELECTRICBIKESTATION"
physicalConfigText AT.Regular             = "REGULAR"
physicalConfigText AT.RegularLitMapFrame  = "REGULARLITMAPFRAME"
physicalConfigText AT.SmartLitMapFrame    = "SMARTLITMAPFRAME"
physicalConfigText AT.SmartMapFrame       = "SMARTMAPFRAME"
physicalConfigText AT.Vault               = "VAULT"

rentalMethodText :: AT.RentalMethod -> T.Text
rentalMethodText AT.Key         = "KEY"
rentalMethodText AT.TransitCard = "TRANSITCARD"
rentalMethodText AT.CreditCard  = "CREDITCARD"
rentalMethodText AT.Phone       = "PHONE"

stationStatusStringText :: AT.StationStatusString -> T.Text
stationStatusStringText AT.InService    = "IN_SERVICE"
stationStatusStringText AT.Maintenance  = "MAINTENANCE"
stationStatusStringText AT.Planned      = "PLANNED"
stationStatusStringText AT.EndOfLife    = "END_OF_LIFE"
stationStatusStringText AT.NotInService = "NOT_IN_SERVICE"
stationStatusStringText AT.NotInstalled = "NOT_INSTALLED"

vehicleTypeText :: AT.TorontoVehicleType -> T.Text
vehicleTypeText AT.Fit            = "FIT"
vehicleTypeText AT.Boost          = "BOOST"
vehicleTypeText AT.Iconic         = "ICONIC"
vehicleTypeText AT.EFit           = "EFIT"
vehicleTypeText AT.EFitG5         = "EFIT G5"
vehicleTypeText AT.CHLOE          = "CHLOE"
vehicleTypeText AT.Cosmo          = "COSMO"
vehicleTypeText AT.Astro          = "ASTRO"
vehicleTypeText AT.Metro          = "METRO"
vehicleTypeText AT.MetroBase      = "METRO_BASE"
vehicleTypeText AT.MetroConnected = "METRO_CONNECTED"
vehicleTypeText AT.Trailer        = "TRAILER"

-- | Encode a Beam 'DB.StationInformation' directly to the exact GBFS-shaped
-- JSON object produced by @toJSON . DB.fromBeamStationInformationToJSON@.
encodeBeamStationInformation :: DB.StationInformation -> Encoding
encodeBeamStationInformation inf =
  pairs
    ( E.pair "station_id"             (E.text (showt (DB._infoStationId inf)))
   <> E.pair "name"                   (E.text (DB._infoName inf))
   <> E.pair "physical_configuration" physCfgEnc
   <> E.pair "lat"                    (E.double (DB._infoLat inf))
   <> E.pair "lon"                    (E.double (DB._infoLon inf))
   <> "altitude"                   .= DB._infoAltitude inf
   <> "address"                    .= DB._infoAddress inf
   <> E.pair "capacity"               (E.int32 (DB._infoCapacity inf))
   <> E.pair "is_charging_station"    (E.bool (DB._infoIsChargingStation inf))
   <> E.pair "rental_methods"         rentalMethodsEnc
   <> E.pair "is_valet_station"       (E.bool (DB._infoIsValetStation inf))
   <> E.pair "is_virtual_station"     (E.bool (DB._infoIsVirtualStation inf))
   <> E.pair "groups"                 (E.list E.text (Vector.toList (DB._infoGroups inf)))
   <> E.pair "obcn"                   (E.text (fromMaybe "" (DB._infoObcn inf)))
   <> E.pair "nearby_distance"        (E.double (DB._infoNearbyDistance inf))
   <> E.pair "_bluetooth_id"          (E.text (fromMaybe "" (DB._infoBluetoothId inf)))
   <> E.pair "_ride_code_support"     (E.bool (DB._infoRideCodeSupport inf))
   <> E.pair "rental_uris"            rentalUrisEnc
    )
  where
    physCfgEnc = case DB._infoPhysicalConfiguration inf of
      Nothing                               -> E.null_
      Just (DB.BeamPhysicalConfiguration p) -> E.text (physicalConfigText p)

    rentalMethods = DB._infoRentalMethods inf
    rentalMethodsEnc
      | Vector.null rentalMethods = E.null_
      | otherwise                 = E.list (\(DB.BeamRentalMethod m) -> E.text (rentalMethodText m))
                                           (Vector.toList rentalMethods)

    uris = DB._infoRentalUris inf
    uriAt i = fromMaybe "" (uris Vector.!? i)
    rentalUrisEnc =
      pairs
        ( E.pair "android" (E.text (uriAt 0))
       <> E.pair "ios"     (E.text (uriAt 1))
       <> E.pair "web"     (E.text (uriAt 2))
        )

-- | Encode a single @(vehicle_type_id, count)@ pair for @vehicle_types_available@.
encodeVehicleTypeCount :: T.Text -> Int32 -> Encoding
encodeVehicleTypeCount !label !cnt =
  pairs
    ( E.pair "vehicle_type_id" (E.text label)
   <> E.pair "count"           (E.int32 cnt)
    )
{-# INLINE encodeVehicleTypeCount #-}

-- | Encode a Beam 'DB.StationStatus' directly to the exact GBFS-shaped JSON
-- object produced by @toJSON . DB.fromBeamStationStatusToJSON@, preserving
-- the exact 11-element @vehicle_types_available@ array order relied on by
-- @station-list.js@ and @station-occupancy.js@.
encodeBeamStationStatus :: DB.StationStatus -> Encoding
encodeBeamStationStatus st =
  pairs
    ( E.pair "station_id"              (E.text (showt sid))
   <> E.pair "num_bikes_available"     (E.int32 (DB._statusNumBikesAvailable common))
   <> E.pair "num_bikes_disabled"      (E.int32 (DB._statusNumBikesDisabled common))
   <> E.pair "num_docks_available"     (E.int32 (DB._statusNumDocksAvailable common))
   <> E.pair "num_docks_disabled"      (E.int32 (DB._statusNumDocksDisabled common))
   <> E.pair "last_reported"           (E.int (utcToPosix (DB._statusLastReported common)))
   <> E.pair "is_charging_station"     (E.bool (DB._statusIsChargingStation common))
   <> E.pair "status"                  (E.text (stationStatusStringText stStr))
   <> E.pair "is_installed"            (E.bool (DB._statusIsInstalled st))
   <> E.pair "is_renting"              (E.bool (DB._statusIsRenting st))
   <> E.pair "is_returning"            (E.bool (DB._statusIsReturning st))
   <> "traffic"                     .= DB._statusTraffic st
   <> E.pair "vehicle_docks_available" docksEnc
   <> E.pair "vehicle_types_available" vtaEnc
    )
  where
    common = DB._statusCommon st
    sid    = DB._unInformationStationId (DB._statusInfoId common)
    DB.BeamStationStatusString stStr = DB._statusStatus st
    vta    = DB._statusVehicleTypesAvailable st

    docksEnc =
      E.list id
        [ pairs
            ( E.pair "vehicle_type_ids" vehicleTypeIdTextsEncoding
           <> E.pair "count"            (E.int32 (DB._statusVehicleDocksAvailable st))
            )
        ]

    -- Exact Map.elems order of TorontoVehicleType (excluding Fit, matching V007.StationStatus):
    vtaEnc =
      E.list id
        [ encodeVehicleTypeCount "BOOST"           (DB._availableBoost          vta)
        , encodeVehicleTypeCount "ICONIC"          (DB._availableIconic         vta)
        , encodeVehicleTypeCount "EFIT"            (DB._availableEfit           vta)
        , encodeVehicleTypeCount "EFIT G5"         (DB._availableEfitG5         vta)
        , encodeVehicleTypeCount "CHLOE"           (DB._availableChloe          vta)
        , encodeVehicleTypeCount "COSMO"           (DB._availableCosmo          vta)
        , encodeVehicleTypeCount "ASTRO"           (DB._availableAstro          vta)
        , encodeVehicleTypeCount "METRO"           (DB._availableMetro          vta)
        , encodeVehicleTypeCount "METRO_BASE"      (DB._availableMetroBase      vta)
        , encodeVehicleTypeCount "METRO_CONNECTED" (DB._availableMetroConnected vta)
        , encodeVehicleTypeCount "TRAILER"         (DB._availableTrailer        vta)
        ]

encodeEmptyFull :: DB.EmptyFull -> Encoding
encodeEmptyFull ef =
  pairs
    ( "empty" .= DB._emptyTime ef
   <> "full"  .= DB._fullTime  ef
    )

encodeEmptyFullRecord :: DB.EmptyFullRecord -> Encoding
encodeEmptyFullRecord rec =
  pairs
    ( E.pair "station_information" (encodeBeamStationInformation (DB._emptyFullInformation rec))
   <> E.pair "station_status"      (encodeBeamStationStatus      (DB._emptyFullStatus      rec))
   <> E.pair "durations"           (encodeEmptyFull              (DB._emptyFullDurations   rec))
    )


-- * Direct encoders & newtypes for haskbike-database API response types

newtype FastEmptyFullRecord = FastEmptyFullRecord { unFastEmptyFullRecord :: DB.EmptyFullRecord }

instance ToJSON FastEmptyFullRecord where
  toJSON     (FastEmptyFullRecord r) = toJSON r
  toEncoding (FastEmptyFullRecord r) = encodeEmptyFullRecord r


encodeStatusIntegral :: StatusIntegral -> Encoding
encodeStatusIntegral integral =
  pairs
    ( E.pair "station_id"                        (E.integer (intStatusStationId                   integral))
   <> E.pair "charging"                          (E.bool    (intStatusCharging                    integral))
   <> E.pair "capacity"                          (E.integer (intStatusCapacity                    integral))
   <> E.pair "total_seconds"                     (E.integer (intStatusTotalSeconds                integral))
   <> E.pair "bikes_available_seconds"           (E.integer (intStatusSecBikesAvailable           integral))
   <> E.pair "bikes_disabled_seconds"            (E.integer (intStatusSecBikesDisabled            integral))
   <> E.pair "docks_available_seconds"           (E.integer (intStatusSecDocksAvailable           integral))
   <> E.pair "docks_disabled_seconds"            (E.integer (intStatusSecDocksDisabled            integral))
   <> E.pair "boost_available_seconds"           (E.integer (intStatusSecBoostAvailable           integral))
   <> E.pair "iconic_available_seconds"          (E.integer (intStatusSecIconicAvailable          integral))
   <> E.pair "efit_available_seconds"            (E.integer (intStatusSecEfitAvailable            integral))
   <> E.pair "efit_g5_available_seconds"         (E.integer (intStatusSecEfitG5Available          integral))
   <> E.pair "chloe_available_seconds"           (E.integer (intStatusSecChloeAvailable           integral))
   <> E.pair "cosmo_available_seconds"           (E.integer (intStatusSecCosmoAvailable           integral))
   <> E.pair "astro_available_seconds"           (E.integer (intStatusSecAstroAvailable           integral))
   <> E.pair "metro_available_seconds"           (E.integer (intStatusSecMetroAvailable           integral))
   <> E.pair "metro_base_available_seconds"      (E.integer (intStatusSecMetroBaseAvailable       integral))
   <> E.pair "metro_connected_available_seconds" (E.integer (intStatusSecMetroConnectedAvailable  integral))
   <> E.pair "trailer_available_seconds"         (E.integer (intStatusSecTrailerAvailable         integral))
    )

newtype FastStatusIntegral = FastStatusIntegral { unFastStatusIntegral :: StatusIntegral }
  deriving (Eq, Show)

instance ToJSON FastStatusIntegral where
  toJSON     (FastStatusIntegral x) = toJSON x
  toEncoding (FastStatusIntegral x) = encodeStatusIntegral x


encodeStatusFactor :: StatusFactor -> Encoding
encodeStatusFactor factor =
  pairs
    ( E.pair "station_id"                                  (E.integer (statusFactorStationId                        factor))
   <> E.pair "charging"                                    (E.bool    (statusFactorCharging                         factor))
   <> E.pair "capacity"                                    (E.integer (statusFactorCapacity                         factor))
   <> E.pair "total_seconds"                               (E.integer (statusFactorTotalSeconds                     factor))
   <> E.pair "bikes_available_factor"                      (E.double  (statusFactorBikesAvailable                   factor))
   <> E.pair "bikes_disabled_factor"                       (E.double  (statusFactorBikesDisabled                    factor))
   <> E.pair "docks_available_factor"                      (E.double  (statusFactorDocksAvailable                   factor))
   <> E.pair "docks_disabled_factor"                       (E.double  (statusFactorDocksDisabled                    factor))
   <> E.pair "boost_available_factor"                      (E.double  (statusFactorBoostAvailable                   factor))
   <> E.pair "iconic_available_factor"                     (E.double  (statusFactorIconicAvailable                  factor))
   <> E.pair "efit_available_factor"                       (E.double  (statusFactorEfitAvailable                    factor))
   <> E.pair "efit_g5_available_factor"                    (E.double  (statusFactorEfitG5Available                  factor))
   <> E.pair "chloe_available_factor"                      (E.double  (statusFactorChloeAvailable                   factor))
   <> E.pair "cosmo_available_factor"                      (E.double  (statusFactorCosmoAvailable                   factor))
   <> E.pair "astro_available_factor"                      (E.double  (statusFactorAstroAvailable                   factor))
   <> E.pair "metro_available_factor"                      (E.double  (statusFactorMetroAvailable                   factor))
   <> E.pair "metro_base_available_factor"                 (E.double  (statusFactorMetroBaseAvailable               factor))
   <> E.pair "metro_connected_available_factor"            (E.double  (statusFactorMetroConnectedAvailable          factor))
   <> E.pair "trailer_available_factor"                    (E.double  (statusFactorTrailerAvailable                 factor))
   <> E.pair "boost_available_factor_normalized"           (E.double  (statusFactorNormalizedBoostAvailable         factor))
   <> E.pair "iconic_available_factor_normalized"          (E.double  (statusFactorNormalizedIconicAvailable        factor))
   <> E.pair "efit_available_factor_normalized"            (E.double  (statusFactorNormalizedEfitAvailable          factor))
   <> E.pair "efit_g5_available_factor_normalized"         (E.double  (statusFactorNormalizedEfitG5Available        factor))
   <> E.pair "chloe_available_factor_normalized"           (E.double  (statusFactorNormalizedChloeAvailable         factor))
   <> E.pair "cosmo_available_factor_normalized"           (E.double  (statusFactorNormalizedCosmoAvailable         factor))
   <> E.pair "astro_available_factor_normalized"           (E.double  (statusFactorNormalizedAstroAvailable         factor))
   <> E.pair "metro_available_factor_normalized"           (E.double  (statusFactorNormalizedMetroAvailable         factor))
   <> E.pair "metro_base_available_factor_normalized"      (E.double  (statusFactorNormalizedMetroBaseAvailable     factor))
   <> E.pair "metro_connected_available_factor_normalized" (E.double  (statusFactorNormalizedMetroConnectedAvailable factor))
    )

newtype FastStatusFactor = FastStatusFactor { unFastStatusFactor :: StatusFactor }
  deriving (Eq, Show)

instance ToJSON FastStatusFactor where
  toJSON     (FastStatusFactor x) = toJSON x
  toEncoding (FastStatusFactor x) = encodeStatusFactor x


encodeDockingEventsCount :: DockingEventsCount -> Encoding
encodeDockingEventsCount events =
  pairs
    ( E.pair "station-id" (E.int32 (DB._infoStationId (_eventsStation events)))
   <> E.pair "dockings"   (encodeCounts _eventsCountDockings)
   <> E.pair "undockings" (encodeCounts _eventsCountUndockings)
    )
  where
    encodeCounts field =
      pairs
        ( E.pair "boost"           (E.int (abs (field (_eventsBoostCount          events))))
       <> E.pair "iconic"          (E.int (abs (field (_eventsIconicCount         events))))
       <> E.pair "efit"            (E.int (abs (field (_eventsEfitCount           events))))
       <> E.pair "efit-g5"         (E.int (abs (field (_eventsEfitG5Count         events))))
       <> E.pair "chloe"           (E.int (abs (field (_eventsChloeCount          events))))
       <> E.pair "cosmo"           (E.int (abs (field (_eventsCosmoCount          events))))
       <> E.pair "astro"           (E.int (abs (field (_eventsAstroCount          events))))
       <> E.pair "metro"           (E.int (abs (field (_eventsMetroCount          events))))
       <> E.pair "metro-base"      (E.int (abs (field (_eventsMetroBaseCount      events))))
       <> E.pair "metro-connected" (E.int (abs (field (_eventsMetroConnectedCount events))))
       <> E.pair "trailer"         (E.int (abs (field (_eventsTrailerCount        events))))
        )

newtype FastDockingEventsCount = FastDockingEventsCount { unFastDockingEventsCount :: DockingEventsCount }
  deriving (Eq, Show)

instance ToJSON FastDockingEventsCount where
  toJSON     (FastDockingEventsCount x) = toJSON x
  toEncoding (FastDockingEventsCount x) = encodeDockingEventsCount x


encodeChargingEvent :: ChargingEvent -> Encoding
encodeChargingEvent ev =
  pairs
    ( E.pair "bike-type" (E.text (vehicleTypeText (_chargedBikeType ev)))
   <> E.pair "count"     (E.int  (_chargedBikeNumber ev))
    )

newtype FastChargingEvent = FastChargingEvent { unFastChargingEvent :: ChargingEvent }
  deriving (Eq, Show)

instance ToJSON FastChargingEvent where
  toJSON     (FastChargingEvent x) = toJSON x
  toEncoding (FastChargingEvent x) = encodeChargingEvent x
