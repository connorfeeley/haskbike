-- |

module Haskbike.Database.Operations.Utils
     ( StationInfoOccRow (..)
     , StationInfoRow (..)
     , StationInfoStatusRow (..)
     , StationStatusRow (..)
     , buildStatusVariationWhere
     , infoStationIdCond
     , infoStationIdCond'
     , latestThresholdTime
     , stationIdCond
     , stationIdCond'
     , stationInformationCols
     , stationInformationRowParser
     , stationOccupancyCols
     , stationOccupancyRowParser
     , stationStatusCols
     , stationStatusRowParser
     ) where

import           Data.Int                                    ( Int32 )
import           Data.List                                   ( intercalate )
import           Data.Time                                   ( UTCTime )
import qualified Data.Vector                                 as Vector

import           Database.Beam
import           Database.Beam.Backend                       ( SqlSerial (..) )
import qualified Database.PostgreSQL.Simple.FromRow          as PG
import qualified Database.PostgreSQL.Simple.ToField          as PG
import qualified Database.PostgreSQL.Simple.Types            as PG

import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationOccupancy
import           Haskbike.Database.Tables.StationStatus


-- | Possible filter condition for station ID.
stationIdCond :: ( HaskellLiteralForQExpr (expr Bool) ~ Bool
                 , SqlEq expr (Columnar f Int32)
                 , Integral a
                 , SqlValable (expr Bool)
                 , SqlValable (Columnar f Int32)
                 , Num (HaskellLiteralForQExpr (Columnar f Int32))
                 )
              => Maybe a
              -> StationStatusT f
              -> expr Bool
stationIdCond (Just stationId) row = (_unInformationStationId . _statusInfoId . _statusCommon) row ==. val_ (fromIntegral stationId)
stationIdCond Nothing           _   = val_ True

stationIdCond' :: ( HaskellLiteralForQExpr (expr SqlBool) ~ Bool
                  , SqlEq expr (Columnar f Int32)
                  , Integral a
                  , SqlValable (expr SqlBool)
                  , SqlValable (Columnar f Int32)
                  , Num (HaskellLiteralForQExpr (Columnar f Int32))
                  )
               => Maybe a -> StationStatusT f -> expr SqlBool
stationIdCond' (Just stationId) row = (_unInformationStationId . _statusInfoId . _statusCommon) row ==?. val_ (fromIntegral stationId)
stationIdCond' Nothing           _   = val_ True


infoStationIdCond :: ( HaskellLiteralForQExpr (expr Bool) ~ Bool
                     , SqlEq expr (Columnar f Int32)
                     , Integral a
                     , SqlValable (expr Bool)
                     , SqlValable (Columnar f Int32)
                     , Num (HaskellLiteralForQExpr (Columnar f Int32))
                     )
                  => Maybe a -> StationInformationT f -> expr Bool
infoStationIdCond (Just stationId') row = _infoStationId row ==. val_ (fromIntegral stationId')
infoStationIdCond Nothing           _   = val_ True


infoStationIdCond' :: ( HaskellLiteralForQExpr (expr SqlBool) ~ Bool
                      , SqlEq expr (Columnar f Int32)
                      , Integral a
                      , SqlValable (expr SqlBool)
                      , SqlValable (Columnar f Int32)
                      , Num (HaskellLiteralForQExpr (Columnar f Int32))
                      )
                   => Maybe a -> StationInformationT f -> expr SqlBool
infoStationIdCond' (Just stationId') row = _infoStationId row ==?. val_ (fromIntegral stationId')
infoStationIdCond' Nothing           _   = val_ True


-- * Shared PostgreSQL-Simple SQL column lists and RowParsers

-- | Column projection list for @station_information@ matching 'stationInformationRowParser'.
stationInformationCols :: String -> String
stationInformationCols alias = intercalate ", " $ map (prefix <>)
  [ "id"
  , "station_id"
  , "name"
  , "physical_configuration"
  , "lat"
  , "lon"
  , "altitude"
  , "address"
  , "capacity"
  , "is_charging_station"
  , "rental_methods"
  , "is_valet_station"
  , "is_virtual_station"
  , "groups"
  , "obcn"
  , "nearby_distance"
  , "bluetooth_id"
  , "ride_code_support"
  , "rental_uris"
  , "active"
  , "reported"
  ]
  where
    prefix = if null alias then "" else alias <> "."

-- | 'PG.RowParser' for 'StationInformation' matching 'stationInformationCols'.
stationInformationRowParser :: PG.RowParser StationInformation
stationInformationRowParser =
  StationInformation
    <$> (SqlSerial <$> PG.field)
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> (Vector.fromList . PG.fromPGArray <$> PG.field)
    <*> PG.field
    <*> PG.field
    <*> (Vector.fromList . PG.fromPGArray <$> PG.field)
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> (Vector.fromList . PG.fromPGArray <$> PG.field)
    <*> PG.field
    <*> PG.field

-- | Column projection list for @station_status@ (V007) matching 'stationStatusRowParser'.
stationStatusCols :: String -> String
stationStatusCols alias = intercalate ", " $ map (prefix <>)
  [ "info_station_id"
  , "info_reported"
  , "station_id"
  , "last_reported"
  , "num_bikes_available"
  , "num_bikes_disabled"
  , "num_docks_available"
  , "num_docks_disabled"
  , "is_charging_station"
  , "status"
  , "is_installed"
  , "is_renting"
  , "is_returning"
  , "traffic"
  , "vehicle_docks_available"
  , "vehicle_types_available_boost"
  , "vehicle_types_available_iconic"
  , "vehicle_types_available_efit"
  , "vehicle_types_available_efit_g5"
  , "vehicle_types_available_chloe"
  , "vehicle_types_available_cosmo"
  , "vehicle_types_available_astro"
  , "vehicle_types_available_metro"
  , "vehicle_types_available_metro_base"
  , "vehicle_types_available_metro_connected"
  , "vehicle_types_available_trailer"
  ]
  where
    prefix = if null alias then "" else alias <> "."

-- | 'PG.RowParser' for 'StationStatus' (V007) matching 'stationStatusCols'.
stationStatusRowParser :: PG.RowParser StationStatus
stationStatusRowParser = do
  common <- StationStatusCommon
    <$> (StationInformationId <$> PG.field <*> PG.field)
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
  st <- PG.field
  isInst <- PG.field
  isRent <- PG.field
  isRet  <- PG.field
  traf   <- PG.field
  vda    <- PG.field
  vta    <- VehicleTypeMixin
    <$> PG.field <*> PG.field <*> PG.field <*> PG.field
    <*> PG.field <*> PG.field <*> PG.field <*> PG.field
    <*> PG.field <*> PG.field <*> PG.field
  pure $ StationStatus common st isInst isRent isRet traf vda vta

-- | Column projection list for @station_occupancy@ matching 'stationOccupancyRowParser'.
stationOccupancyCols :: String -> String
stationOccupancyCols alias = intercalate ", " $ map (prefix <>)
  [ "station_id"
  , "reported"
  , "calculated"
  , "range_start"
  , "range_end"
  , "empty_thresh"
  , "full_thresh"
  , "empty_sec"
  , "full_sec"
  ]
  where
    prefix = if null alias then "" else alias <> "."

-- | 'PG.RowParser' for 'StationOccupancy' matching 'stationOccupancyCols'.
stationOccupancyRowParser :: PG.RowParser StationOccupancy
stationOccupancyRowParser =
  StationOccupancy
    <$> (StationInformationId <$> PG.field <*> PG.field)
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field
    <*> PG.field

newtype StationInfoRow = StationInfoRow { unStationInfoRow :: StationInformation }
instance PG.FromRow StationInfoRow where
  fromRow = StationInfoRow <$> stationInformationRowParser

newtype StationStatusRow = StationStatusRow { unStationStatusRow :: StationStatus }
instance PG.FromRow StationStatusRow where
  fromRow = StationStatusRow <$> stationStatusRowParser

newtype StationInfoStatusRow = StationInfoStatusRow { unStationInfoStatusRow :: (StationInformation, StationStatus) }
instance PG.FromRow StationInfoStatusRow where
  fromRow = StationInfoStatusRow <$> ((,) <$> stationInformationRowParser <*> stationStatusRowParser)

newtype StationInfoOccRow = StationInfoOccRow { unStationInfoOccRow :: (StationInformation, StationOccupancy) }
instance PG.FromRow StationInfoOccRow where
  fromRow = StationInfoOccRow <$> ((,) <$> stationInformationRowParser <*> stationOccupancyRowParser)

-- | Build a parameterized SQL @WHERE@ predicate from a 'StatusVariationQuery'.
--
-- Emits concrete @last_reported >= ?@ and @last_reported <= ?@ clauses only when
-- bounds are present so PostgreSQL performs static partition pruning.
buildStatusVariationWhere :: String -> StatusVariationQuery -> (String, [PG.Action])
buildStatusVariationWhere alias (StatusVariationQuery mStationId thresholds) =
  let prefix = if null alias then "" else alias <> "."
      sidClause = case mStationId of
        Just sid -> [(prefix <> "info_station_id = ?", PG.toField sid)]
        Nothing  -> []
      threshClauses = map toClause thresholds
      toClause (EarliestTime t) = (prefix <> "last_reported >= ?", PG.toField t)
      toClause (LatestTime t)   = (prefix <> "last_reported <= ?", PG.toField t)
      allClauses = sidClause <> threshClauses
  in case allClauses of
       [] -> ("TRUE", [])
       cs -> (intercalate " AND " (map fst cs), map snd cs)

-- | Return the tightest (minimum) 'LatestTime' threshold in a 'StatusVariationQuery', if any.
latestThresholdTime :: StatusVariationQuery -> Maybe UTCTime
latestThresholdTime (StatusVariationQuery _ thresholds) =
  case [ t | LatestTime t <- thresholds ] of
    [] -> Nothing
    ts -> Just (minimum ts)
