{-# LANGUAGE DeriveAnyClass            #-}
{-# LANGUAGE DerivingVia               #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE UndecidableInstances      #-}

-- | V007 station_status table definition and migration step.
--
-- V007 adds @vehicle_types_available_metro_base@, @vehicle_types_available_metro_connected@,
-- and @vehicle_types_available_trailer@ via 'alterTable' \/ 'addColumn' on top of the V001 shape.

module Haskbike.Database.Schema.V007.StationStatus
     ( BeamStationStatusString (..)
     , PrimaryKey (StationStatusId, _unStatusLastReported, _unStatusStationId)
     , StationInfoLink (..)
     , StationStatus
     , StationStatusCommon
     , StationStatusCommonMixin (..)
     , StationStatusId
     , StationStatusT (..)
     , VehicleTypeCounts
     , VehicleTypeMixin (..)
     , extraStatusMigrations
     , extraVehicleTypeColumnMigrations
     , fromBeamStationStatusToJSON
     , fromJSONToBeamStationStatus
     , migrateStationStatusAddVehicleTypes
     , resolveStatusIsChargingStation
     , stationStatusModification
     , stationStatusType
     , statusCommon
     , statusInfoId
     , statusIsChargingStation
     , statusIsInstalled
     , statusIsRenting
     , statusIsReturning
     , statusLastReported
     , statusNumBikesAvailable
     , statusNumBikesDisabled
     , statusNumDocksAvailable
     , statusNumDocksDisabled
     , statusStationId
     , statusStatus
     , statusTraffic
     , statusVehicleDocksAvailable
     , statusVehicleTypesAvailable
     , unStatusLastReported
     , unStatusStationId
     , vehicleTypesAvailableAstro
     , vehicleTypesAvailableBoost
     , vehicleTypesAvailableChloe
     , vehicleTypesAvailableCosmo
     , vehicleTypesAvailableEfit
     , vehicleTypesAvailableEfitG5
     , vehicleTypesAvailableIconic
     , vehicleTypesAvailableMetro
     , vehicleTypesAvailableMetroBase
     , vehicleTypesAvailableMetroConnected
     , vehicleTypesAvailableTrailer
     ) where

import           Control.Lens

import           Data.Coerce                                       ( coerce )
import           Data.Int
import qualified Data.Map                                          as Map
import           Data.Maybe                                        ( listToMaybe )
import qualified Data.Text                                         as T
import           Data.Time

import           Database.Beam
import           Database.Beam.Migrate
import           Database.Beam.Postgres                            ( Postgres )

import qualified Haskbike.API.StationStatus                        as AT
import qualified Haskbike.API.VehicleType                          as AT
import           Haskbike.Database.Schema.V001.StationInformation
import           Haskbike.Database.Schema.V001.StationStatus       ( BeamStationStatusString (..),
                                                                     extraStatusMigrations,
                                                                     extraVehicleTypeColumnMigrations,
                                                                     stationStatusType )
import qualified Haskbike.Database.Schema.V001.StationStatus       as V001
import           Haskbike.Database.Schema.V001.StationStatusCommon
import qualified Haskbike.Database.Schema.V001.VehicleTypeMixin    as V001V
import           Haskbike.Database.Schema.V007.VehicleTypeMixin


-- | Declare a (Beam) table for the V007 'StationStatus' type.
data StationStatusT f where
  StationStatus :: { _statusCommon                :: StationStatusCommonMixin f
                   , _statusStatus                :: Columnar f BeamStationStatusString
                   , _statusIsInstalled           :: Columnar f Bool
                   , _statusIsRenting             :: Columnar f Bool
                   , _statusIsReturning           :: Columnar f Bool
                   , _statusTraffic               :: Columnar f (Maybe T.Text)
                   , _statusVehicleDocksAvailable :: Columnar f Int32
                   , _statusVehicleTypesAvailable :: VehicleTypeMixin f
                   } -> StationStatusT f
  deriving (Generic, Beamable)

type StationStatus   = StationStatusT Identity
type StationStatusId = PrimaryKey StationStatusT Identity
deriving instance Show StationStatusId
deriving instance Eq   StationStatusId
deriving instance Show StationStatus
deriving instance Eq   StationStatus

instance Table StationStatusT where
  data PrimaryKey StationStatusT f =
    StationStatusId { _unStatusStationId    :: PrimaryKey StationInformationT f
                    , _unStatusLastReported :: Columnar f UTCTime
                    }
    deriving (Generic, Beamable)
  primaryKey = StationStatusId <$> (_statusInfoId . _statusCommon) <*> (_statusLastReported . _statusCommon)

-- | PrimaryKey lenses.
unStatusLastReported :: Lens' (PrimaryKey StationStatusT f) (Columnar f UTCTime)
unStatusLastReported key (StationStatusId stationId lastReported) = fmap (StationStatusId stationId) (key lastReported)
{-# INLINE unStatusLastReported #-}

unStatusStationId :: Lens' (PrimaryKey StationStatusT f) (PrimaryKey StationInformationT f)
unStatusStationId key (StationStatusId stationId lastReported) = fmap (`StationStatusId` lastReported) (key stationId)
{-# INLINE unStatusStationId #-}

-- | StationStatus Lenses.
statusCommon                        :: Getter (StationStatusT f) (StationStatusCommonMixin f)
statusInfoId                        :: Getter (StationStatusT f) (PrimaryKey StationInformationT f)
statusStationId                     :: Lens' (StationStatusT f) (C f Int32)
statusLastReported                  :: Lens' (StationStatusT f) (C f UTCTime)
statusNumBikesAvailable             :: Lens' (StationStatusT f) (C f Int32)
statusNumBikesDisabled              :: Lens' (StationStatusT f) (C f Int32)
statusNumDocksAvailable             :: Lens' (StationStatusT f) (C f Int32)
statusNumDocksDisabled              :: Lens' (StationStatusT f) (C f Int32)
statusIsChargingStation             :: Lens' (StationStatusT f) (C f Bool)
statusStatus                        :: Lens' (StationStatusT f) (C f BeamStationStatusString)
statusIsInstalled                   :: Lens' (StationStatusT f) (C f Bool)
statusIsRenting                     :: Lens' (StationStatusT f) (C f Bool)
statusIsReturning                   :: Lens' (StationStatusT f) (C f Bool)
statusTraffic                       :: Lens' (StationStatusT f) (C f (Maybe T.Text))
statusVehicleDocksAvailable         :: Lens' (StationStatusT f) (C f Int32)
statusVehicleTypesAvailable         :: Getter (StationStatusT f) (VehicleTypeMixin f)
vehicleTypesAvailableBoost          :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableIconic         :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableEfit           :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableEfitG5         :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableChloe          :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableCosmo          :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableAstro          :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableMetro          :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableMetroBase      :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableMetroConnected :: Lens' (StationStatusT f) (C f Int32)
vehicleTypesAvailableTrailer        :: Lens' (StationStatusT f) (C f Int32)

statusCommon = to _statusCommon
statusVehicleTypesAvailable = to _statusVehicleTypesAvailable
statusInfoId = to (_statusInfoId . _statusCommon)
StationStatus (StationStatusCommon _ (LensFor statusStationId)         _ _ _ _ _ _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ (LensFor statusLastReported)      _ _ _ _ _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ _ (LensFor statusNumBikesAvailable) _ _ _ _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ _ _ (LensFor statusNumBikesDisabled)  _ _ _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ _ _ _ (LensFor statusNumDocksAvailable) _ _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ _ _ _ _ (LensFor statusNumDocksDisabled)  _) _ _ _ _ _ _ _ = tableLenses
StationStatus (StationStatusCommon _ _ _ _ _ _ _ (LensFor statusIsChargingStation)) _ _ _ _ _ _ _ = tableLenses
StationStatus _ (LensFor statusStatus)                                                _ _ _ _ _ _ = tableLenses
StationStatus _ _ (LensFor statusIsInstalled)                                           _ _ _ _ _ = tableLenses
StationStatus _ _ _ (LensFor statusIsRenting)                                             _ _ _ _ = tableLenses
StationStatus _ _ _ _ (LensFor statusIsReturning)                                           _ _ _ = tableLenses
StationStatus _ _ _ _ _ (LensFor statusTraffic)                                               _ _ = tableLenses
StationStatus _ _ _ _ _ _ (LensFor statusVehicleDocksAvailable)                                 _ = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin (LensFor vehicleTypesAvailableBoost)          _ _ _ _ _ _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ (LensFor vehicleTypesAvailableIconic)         _ _ _ _ _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ (LensFor vehicleTypesAvailableEfit)           _ _ _ _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ (LensFor vehicleTypesAvailableEfitG5)         _ _ _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ (LensFor vehicleTypesAvailableChloe)          _ _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ (LensFor vehicleTypesAvailableCosmo)          _ _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ _ (LensFor vehicleTypesAvailableAstro)          _ _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ _ _ (LensFor vehicleTypesAvailableMetro)          _ _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ _ _ _ (LensFor vehicleTypesAvailableMetroBase)      _ _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ _ _ _ _ (LensFor vehicleTypesAvailableMetroConnected) _) = tableLenses
StationStatus _ _ _ _ _ _ _ (VehicleTypeMixin _ _ _ _ _ _ _ _ _ _ (LensFor vehicleTypesAvailableTrailer)       ) = tableLenses


-- | Convert from the JSON StationStatus to the V007 Beam StationStatus type.
fromJSONToBeamStationStatus :: StationInfoLink -> AT.StationStatus -> Maybe (StationStatusT (QExpr Postgres s))
fromJSONToBeamStationStatus link status
  | Just lastReported <- status ^. AT.statusLastReported = Just $
  StationStatus { _statusCommon = StationStatusCommon { _statusInfoId                = val_ (_linkInfoId link)
                                                      , _statusStationId             = val_ (fromIntegral $ status ^. AT.statusStationId)
                                                      , _statusLastReported          = as_ @UTCTime (val_ lastReported)
                                                      , _statusNumBikesAvailable     = fromIntegral $ status ^. AT.statusNumBikesAvailable
                                                      , _statusNumBikesDisabled      = fromIntegral $ status ^. AT.statusNumBikesDisabled
                                                      , _statusNumDocksAvailable     = fromIntegral $ status ^. AT.statusNumDocksAvailable
                                                      , _statusNumDocksDisabled      = fromIntegral $ status ^. AT.statusNumDocksDisabled
                                                      , _statusIsChargingStation     = val_ $ resolveStatusIsChargingStation link (status ^. AT.statusIsChargingStation)
                                                      }
                , _statusStatus                = val_ (coerce $ status ^. AT.statusStatus :: BeamStationStatusString)
                , _statusIsInstalled           = val_ $ status ^. AT.statusIsInstalled
                , _statusIsRenting             = val_ $ status ^. AT.statusIsRenting
                , _statusIsReturning           = val_ $ status ^. AT.statusIsReturning
                , _statusTraffic               = val_ $ status ^. AT.statusTraffic
                , _statusVehicleDocksAvailable = maybe 0 (fromIntegral . AT.dock_count) $ listToMaybe $ status ^. AT.statusVehicleDocksAvailable
                , _statusVehicleTypesAvailable = val_ $ VehicleTypeMixin
                    num_boost num_iconic num_efit num_efit_g5 num_chloe num_cosmo num_astro num_metro
                    num_metro_base num_metro_connected num_trailer
                }
  | otherwise = Nothing
  where
    vta = AT._statusVehicleTypesAvailable status
    findByType vehicle_type = (maybe 0 (fromIntegral . AT.vehicleTypeCnt) . Map.lookup vehicle_type) vta
    num_boost           = findByType AT.Boost
    num_iconic          = findByType AT.Iconic
    num_efit            = findByType AT.EFit
    num_efit_g5         = findByType AT.EFitG5
    num_chloe           = findByType AT.CHLOE
    num_cosmo           = findByType AT.Cosmo
    num_astro           = findByType AT.Astro
    num_metro           = findByType AT.Metro
    num_metro_base      = findByType AT.MetroBase
    num_metro_connected = findByType AT.MetroConnected
    num_trailer         = findByType AT.Trailer

-- | Convert from the V007 Beam StationStatus type to the JSON StationStatus.
fromBeamStationStatusToJSON :: StationStatus -> AT.StationStatus
fromBeamStationStatusToJSON status =
  AT.StationStatus { AT._statusStationId             = fromIntegral $ status ^. statusInfoId . unInformationStationId
                   , AT._statusNumBikesAvailable     = fromIntegral $ status ^. statusNumBikesAvailable
                   , AT._statusNumBikesDisabled      = fromIntegral $ status ^. statusNumBikesDisabled
                   , AT._statusNumDocksAvailable     = fromIntegral $ status ^. statusNumDocksAvailable
                   , AT._statusNumDocksDisabled      = fromIntegral $ status ^. statusNumDocksDisabled
                   , AT._statusLastReported          = coerce (Just (status ^. statusLastReported))
                   , AT._statusIsChargingStation     = Just (status ^. statusIsChargingStation)
                   , AT._statusStatus                = coerce (status ^. statusStatus)
                   , AT._statusIsInstalled           = status ^. statusIsInstalled
                   , AT._statusIsRenting             = status ^. statusIsRenting
                   , AT._statusIsReturning           = status ^. statusIsReturning
                   , AT._statusTraffic               = status ^. statusTraffic
                   , AT._statusVehicleDocksAvailable = [ AT.VehicleDock
                                                         (map (T.pack . show)
                                                           [ AT.Boost, AT.Iconic, AT.EFit, AT.EFitG5
                                                           , AT.CHLOE, AT.Cosmo, AT.Astro, AT.Metro
                                                           , AT.MetroBase, AT.MetroConnected, AT.Trailer
                                                           ])
                                                         (fromIntegral $ status ^. statusVehicleDocksAvailable)
                                                       ]
                   , AT._statusVehicleTypesAvailable =
                     Map.fromList [ (AT.Boost,          AT.VehicleType AT.Boost          (fromIntegral (status ^. vehicleTypesAvailableBoost)))
                                  , (AT.Iconic,         AT.VehicleType AT.Iconic         (fromIntegral (status ^. vehicleTypesAvailableIconic)))
                                  , (AT.EFit,           AT.VehicleType AT.EFit           (fromIntegral (status ^. vehicleTypesAvailableEfit)))
                                  , (AT.EFitG5,         AT.VehicleType AT.EFitG5         (fromIntegral (status ^. vehicleTypesAvailableEfitG5)))
                                  , (AT.CHLOE,          AT.VehicleType AT.CHLOE          (fromIntegral (status ^. vehicleTypesAvailableChloe)))
                                  , (AT.Cosmo,          AT.VehicleType AT.Cosmo          (fromIntegral (status ^. vehicleTypesAvailableCosmo)))
                                  , (AT.Astro,          AT.VehicleType AT.Astro          (fromIntegral (status ^. vehicleTypesAvailableAstro)))
                                  , (AT.Metro,          AT.VehicleType AT.Metro          (fromIntegral (status ^. vehicleTypesAvailableMetro)))
                                  , (AT.MetroBase,      AT.VehicleType AT.MetroBase      (fromIntegral (status ^. vehicleTypesAvailableMetroBase)))
                                  , (AT.MetroConnected, AT.VehicleType AT.MetroConnected (fromIntegral (status ^. vehicleTypesAvailableMetroConnected)))
                                  , (AT.Trailer,        AT.VehicleType AT.Trailer        (fromIntegral (status ^. vehicleTypesAvailableTrailer)))
                                  ]
                   }


-- * Table modifications and migrations.

stationStatusModification :: T.Text -> EntityModification (DatabaseEntity be db) be (TableEntity StationStatusT)
stationStatusModification tableName =
  setEntityName tableName <> modifyTableFields tableModification
  { _statusCommon                = stationStatusCommonFields ""
  , _statusStatus                = "status"
  , _statusIsInstalled           = "is_installed"
  , _statusIsRenting             = "is_renting"
  , _statusIsReturning           = "is_returning"
  , _statusTraffic               = "traffic"
  , _statusVehicleDocksAvailable = "vehicle_docks_available"
  , _statusVehicleTypesAvailable = vehicleTypeFields "vehicle_types_available_"
  }

-- | Sequential migration step adding @vehicle_types_available_metro_base@,
-- @vehicle_types_available_metro_connected@, and @vehicle_types_available_trailer@
-- via @ALTER TABLE ... ADD COLUMN ... INT NOT NULL DEFAULT 0@.
migrateStationStatusAddVehicleTypes :: CheckedDatabaseEntity Postgres db (TableEntity V001.StationStatusT)
                                    -> Migration Postgres (CheckedDatabaseEntity Postgres db' (TableEntity StationStatusT))
migrateStationStatusAddVehicleTypes old =
  alterTable old $ \tbl -> do
    metroBase      <- addColumn (field "vehicle_types_available_metro_base"      int notNull (defaultTo_ 0))
    metroConnected <- addColumn (field "vehicle_types_available_metro_connected" int notNull (defaultTo_ 0))
    trailer        <- addColumn (field "vehicle_types_available_trailer"         int notNull (defaultTo_ 0))
    let oldVta = V001._statusVehicleTypesAvailable tbl
    pure StationStatus
      { _statusCommon                = V001._statusCommon                tbl
      , _statusStatus                = V001._statusStatus                tbl
      , _statusIsInstalled           = V001._statusIsInstalled           tbl
      , _statusIsRenting             = V001._statusIsRenting             tbl
      , _statusIsReturning           = V001._statusIsReturning           tbl
      , _statusTraffic               = V001._statusTraffic               tbl
      , _statusVehicleDocksAvailable = V001._statusVehicleDocksAvailable tbl
      , _statusVehicleTypesAvailable = VehicleTypeMixin
          { _availableBoost          = V001V._availableBoost  oldVta
          , _availableIconic         = V001V._availableIconic oldVta
          , _availableEfit           = V001V._availableEfit   oldVta
          , _availableEfitG5         = V001V._availableEfitG5 oldVta
          , _availableChloe          = V001V._availableChloe  oldVta
          , _availableCosmo          = V001V._availableCosmo  oldVta
          , _availableAstro          = V001V._availableAstro  oldVta
          , _availableMetro          = V001V._availableMetro  oldVta
          , _availableMetroBase      = metroBase
          , _availableMetroConnected = metroConnected
          , _availableTrailer        = trailer
          }
      }
