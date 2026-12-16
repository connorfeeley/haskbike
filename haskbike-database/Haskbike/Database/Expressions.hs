{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

{-# LANGUAGE PartialTypeSignatures #-}

-- | This module contains expressions for querying the database.

module Haskbike.Database.Expressions
     ( StationStatusVisRow (..)
     , disabledDocksExpr
     , infoByIdE
     , infoByIdQ
     , insertStationInformationExpr
     , integrateColumns
     , queryChargingInfrastructure
     , queryChargingInfrastructureE
     , queryCurrentSystemStatusSnapshot
     , queryLatestInfo
     , queryLatestInfoBefore
     , queryLatestInfoLookup
     , queryLatestQueryLogs
     , queryLatestQueryLogsE
     , queryLatestQueryLogsNubE
     , queryLatestStatusBetweenExpr
     , queryLatestStatusLookup
     , queryLatestStatuses
     , queryLatestSystemInfoBetweenE
     , queryLatestSystemInfoE
     , queryStationBefore
     , queryStationBeforeExpr
     , queryStationIdExpr
     , queryStationIdLikeExpr
     , queryStationStatusExpr
     , querySystemStatusAtRangeExpr
     , querySystemStatusAtRangeQ
     , statusBetween
     , statusBetweenExpr
     , statusBetweenVisDedup
     , statusInfoBetweenExpr
     , systemStatusBetweenExpr
     , timeDelta
     ) where

import           Control.Arrow                               ( (&&&) )
import           Control.Lens                                hiding ( reuse, (<.) )

import           Data.Containers.ListUtils
import           Data.Int                                    ( Int32 )
import qualified Data.Map                                    as Map
import           Data.Maybe                                  ( fromMaybe, listToMaybe )
import           Data.String                                 ( IsString, fromString )
import qualified Data.Text                                   as T
import qualified Data.Text                                   as Text
import           Data.Time
import           Data.Time.Extras

import           Database.Beam                               hiding ( Database )
import           Database.Beam.Backend                       ( HasSqlValueSyntax, timestampType )
import           Database.Beam.Backend.SQL                   ( BeamSqlBackend, HasSqlValueSyntax (..) )
import           Database.Beam.Backend.SQL.BeamExtensions    ( BeamHasInsertOnConflict (anyConflict, onConflictDoNothing),
                                                               insertOnConflict )
import           Database.Beam.Postgres                      ( Postgres )
import qualified Database.Beam.Postgres                      as Pg
import           Database.Beam.Postgres.Full                 hiding ( insert )
import           Database.Beam.Postgres.Syntax
import qualified Database.Beam.Query.Adhoc                   as Adhoc
import           Database.Beam.Query.CTE                     ( QAnyScope )
import qualified Database.PostgreSQL.Simple                  as PG
import qualified Database.PostgreSQL.Simple.FromRow          as PG
import qualified Database.PostgreSQL.Simple.Types            as PG

import           Effectful

import qualified Haskbike.API.ResponseWrapper                as AT
import qualified Haskbike.API.StationInformation             as AT
import qualified Haskbike.API.StationStatus                  as AT
import qualified Haskbike.API.SystemInformation              as AT
import           Haskbike.Database.BikeShare
import           Haskbike.Database.DaysAgo
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Operations.Utils          ( StationInfoStatusRow (..), stationInformationCols,
                                                               stationStatusCols )
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationLookup
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Effects.Database                   ( Database, withDbConnection, withPostgres )
import           Haskbike.TimeInterval

import           Text.Pretty.Simple.Extras


-- | Difference between two epochs.
timeDelta :: (HasSqlTime t, Integral b)
          => QGenExpr ctx Postgres s t -> QGenExpr ctx Postgres s t -> QGenExpr ctx Postgres s b
timeDelta a b = cast_ (extract_ Pg.epoch_ a - extract_ Pg.epoch_ b) int


-- | Expression to query the all statuses for the system between two times.
systemStatusBetweenExpr :: UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s))
systemStatusBetweenExpr start_time end_time =
  do
    info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
    status <- all_ (bikeshareDb ^. bikeshareStationStatus)
    guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info &&.
            between_  (status ^. statusLastReported) (val_ start_time) (val_ end_time)
           )
    pure status

statusBetween :: Database :> es => Int -> UTCTime -> UTCTime -> Eff es [StationStatus]
statusBetween stationId startTime endTime = do
  withPostgres .
    runSelectReturningList . select $ -- limit_ 10000 $
    statusBetweenExpr (fromIntegral stationId) startTime endTime


-- | Slim projection of a @station_status@ row containing only the 14 columns
-- needed for single-station visualization (avoiding decoding the other 12
-- unused columns and Beam's per-row 'FromBackendRow' overhead).
data StationStatusVisRow = StationStatusVisRow
  { _ssvrLastReported    :: !UTCTime
  , _ssvrIsCharging      :: !Bool
  , _ssvrBikesAvailable  :: !Int32
  , _ssvrBikesDisabled   :: !Int32
  , _ssvrDocksAvailable  :: !Int32
  , _ssvrDocksDisabled   :: !Int32
  , _ssvrAvailableBoost  :: !Int32
  , _ssvrAvailableIconic :: !Int32
  , _ssvrAvailableEfit   :: !Int32
  , _ssvrAvailableEfitG5 :: !Int32
  , _ssvrAvailableChloe  :: !Int32
  , _ssvrAvailableCosmo  :: !Int32
  , _ssvrAvailableAstro  :: !Int32
  , _ssvrAvailableMetro  :: !Int32
  } deriving (Show, Eq)

instance PG.FromRow StationStatusVisRow where
  fromRow =
    StationStatusVisRow
      <$> PG.field <*> PG.field <*> PG.field <*> PG.field
      <*> PG.field <*> PG.field <*> PG.field <*> PG.field
      <*> PG.field <*> PG.field <*> PG.field <*> PG.field
      <*> PG.field <*> PG.field

-- | Query deduplicated single-station status rows for visualization between
-- @[startTime, endTime]@ directly via @postgresql-simple@.
--
-- Projects only the 14 columns rendered by @StationStatusVisualization@ and
-- performs lossless @StepAfter@ consecutive-unchanged deduplication in
-- PostgreSQL using @LAG()@ / @LEAD()@ window functions — always preserving
-- the first row, every row where any plotted count or charging flag changed,
-- and the final row. Uses static @last_reported >= ? AND last_reported <= ?@
-- bounds for PostgreSQL partition pruning and index-ordered scans.
statusBetweenVisDedup :: Database :> es => Int -> UTCTime -> UTCTime -> Eff es [StationStatusVisRow]
statusBetweenVisDedup stationId startTime endTime =
  withDbConnection (\conn -> PG.query conn sql (fromIntegral stationId :: Int32, startTime, endTime))
  where
    sql = fromString
      "WITH distinct_status AS ( \
      \  SELECT DISTINCT ON (s.last_reported) \
      \    s.last_reported, \
      \    s.is_charging_station, \
      \    s.num_bikes_available, \
      \    s.num_bikes_disabled, \
      \    s.num_docks_available, \
      \    s.num_docks_disabled, \
      \    s.vehicle_types_available_boost, \
      \    s.vehicle_types_available_iconic, \
      \    s.vehicle_types_available_efit, \
      \    s.vehicle_types_available_efit_g5, \
      \    s.vehicle_types_available_chloe, \
      \    s.vehicle_types_available_cosmo, \
      \    s.vehicle_types_available_astro, \
      \    s.vehicle_types_available_metro \
      \  FROM station_status s \
      \  WHERE s.info_station_id = ? \
      \    AND s.last_reported >= ? \
      \    AND s.last_reported <= ? \
      \  ORDER BY s.last_reported ASC, s.info_reported DESC \
      \), \
      \windowed AS ( \
      \  SELECT \
      \    d.*, \
      \    LAG(d.last_reported)                   OVER w AS prev_ts, \
      \    LEAD(d.last_reported)                  OVER w AS next_ts, \
      \    LAG(d.is_charging_station)             OVER w AS prev_charging, \
      \    LAG(d.num_bikes_available)             OVER w AS prev_bikes_avail, \
      \    LAG(d.num_bikes_disabled)              OVER w AS prev_bikes_dis, \
      \    LAG(d.num_docks_available)             OVER w AS prev_docks_avail, \
      \    LAG(d.num_docks_disabled)              OVER w AS prev_docks_dis, \
      \    LAG(d.vehicle_types_available_boost)   OVER w AS prev_boost, \
      \    LAG(d.vehicle_types_available_iconic)  OVER w AS prev_iconic, \
      \    LAG(d.vehicle_types_available_efit)    OVER w AS prev_efit, \
      \    LAG(d.vehicle_types_available_efit_g5) OVER w AS prev_efit_g5, \
      \    LAG(d.vehicle_types_available_chloe)   OVER w AS prev_chloe, \
      \    LAG(d.vehicle_types_available_cosmo)   OVER w AS prev_cosmo, \
      \    LAG(d.vehicle_types_available_astro)   OVER w AS prev_astro, \
      \    LAG(d.vehicle_types_available_metro)   OVER w AS prev_metro \
      \  FROM distinct_status d \
      \  WINDOW w AS (ORDER BY d.last_reported ASC) \
      \) \
      \SELECT \
      \  last_reported, \
      \  is_charging_station, \
      \  num_bikes_available, \
      \  num_bikes_disabled, \
      \  num_docks_available, \
      \  num_docks_disabled, \
      \  vehicle_types_available_boost, \
      \  vehicle_types_available_iconic, \
      \  vehicle_types_available_efit, \
      \  vehicle_types_available_efit_g5, \
      \  vehicle_types_available_chloe, \
      \  vehicle_types_available_cosmo, \
      \  vehicle_types_available_astro, \
      \  vehicle_types_available_metro \
      \FROM windowed \
      \WHERE prev_ts IS NULL \
      \   OR next_ts IS NULL \
      \   OR is_charging_station             IS DISTINCT FROM prev_charging \
      \   OR num_bikes_available             IS DISTINCT FROM prev_bikes_avail \
      \   OR num_bikes_disabled              IS DISTINCT FROM prev_bikes_dis \
      \   OR num_docks_available             IS DISTINCT FROM prev_docks_avail \
      \   OR num_docks_disabled              IS DISTINCT FROM prev_docks_dis \
      \   OR vehicle_types_available_boost   IS DISTINCT FROM prev_boost \
      \   OR vehicle_types_available_iconic  IS DISTINCT FROM prev_iconic \
      \   OR vehicle_types_available_efit    IS DISTINCT FROM prev_efit \
      \   OR vehicle_types_available_efit_g5 IS DISTINCT FROM prev_efit_g5 \
      \   OR vehicle_types_available_chloe   IS DISTINCT FROM prev_chloe \
      \   OR vehicle_types_available_cosmo   IS DISTINCT FROM prev_cosmo \
      \   OR vehicle_types_available_astro   IS DISTINCT FROM prev_astro \
      \   OR vehicle_types_available_metro   IS DISTINCT FROM prev_metro \
      \ORDER BY last_reported ASC"


-- | Expression to query the statuses for a station between two times.
statusBetweenExpr :: Int32 -> UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s))
statusBetweenExpr stationId startTime endTime = do
  -- Never return two statuses for the same (_statusLastReported, (_unInformationStationId . _statusInfoId . _statusCommon)) - this breaks the graph rendering.
  -- This can happen if the station information changes (reported) without the status changing.
  status <- Pg.pgNubBy_ (_statusLastReported . _statusCommon &&& (_unInformationStationId . _statusInfoId . _statusCommon)) $
            orderBy_ (asc_ . _statusLastReported . _statusCommon)
            (all_ (bikeshareDb ^. bikeshareStationStatus))
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. val_ stationId &&.
          between_ (status ^. statusLastReported) (val_ startTime) (val_ endTime))
  pure status

-- | Expression to query the station information and statuse for a station between two times.
statusInfoBetweenExpr :: Int32 -> UTCTime -> UTCTime
                      -> Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationStatusT (QGenExpr QValueContext Postgres s))
statusInfoBetweenExpr stationId startTime endTime = do
  -- Never return two statuses for the same (_statusLastReported, (_unInformationStationId . _statusInfoId . _statusCommon)) - this breaks the graph rendering.
  -- This can happen if the station information changes (reported) without the status changing.
  status <- Pg.pgNubBy_ (_statusLastReported . _statusCommon &&& (_unInformationStationId . _statusInfoId . _statusCommon)) $
            orderBy_ (asc_ . _statusLastReported . _statusCommon)
            (all_ (bikeshareDb ^. bikeshareStationStatus))
  info   <- lateral_ status $ \status' -> do
            nub_ $ related_ (bikeshareDb ^. bikeshareStationInformation) ((_statusInfoId . _statusCommon) status')
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. val_ stationId &&.
          between_ (status ^. statusLastReported) (val_ startTime) (val_ endTime))
  pure (info, status)


infoByIdQ :: Database :> es => Int -> Eff es [StationInformation]
infoByIdQ stationId = withPostgres . runSelectReturningList . selectWith $ infoByIdE [fromIntegral stationId]

-- | Expression to query information for stations by their IDs.
-- Joins @station_lookup@ directly to @station_information@ by primary key without touching @station_status@.
infoByIdE :: [Int32] -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
infoByIdE stationIds = do
  info         <- selecting $ all_ (bikeshareDb ^. bikeshareStationInformation)
  statusLookup <- selecting $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    info' <- reuse info
    statusLookup' <- reuse statusLookup
    guard_' ((_unStatusStationId . _stnLookup) statusLookup' `references_'` info')
    guard_ (_infoStationId info' `in_` map val_ stationIds)
    pure info'

-- | Insert station information into the database.
insertStationInformationExpr :: [(UTCTime, AT.StationInformation)] -> SqlInsert Postgres StationInformationT
insertStationInformationExpr stations =
  insert (bikeshareDb ^. bikeshareStationInformation)
  (insertExpressions (map (uncurry fromJSONToBeamStationInformation) stations))
  -- (conflictingFields primaryKey) (onConflictUpdateInstead (\i -> ( _infoName                    i
  --                                                                , _infoPhysicalConfiguration   i
  --                                                                , _infoCapacity                i
  --                                                                , _infoIsChargingStation       i
  --                                                                , _infoIsValetStation          i
  --                                                                , _infoIsVirtualStation        i
  --                                                                , _infoActive                  i
  --                                                                )
  --                                                         ))

disabledDocksExpr :: Q Postgres BikeshareDb s (QGenExpr QValueContext Postgres s Text.Text, QGenExpr QValueContext Postgres s Int32)
disabledDocksExpr = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status <- all_ (bikeshareDb ^. bikeshareStationStatus)
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info &&. status ^. statusNumDocksDisabled >. 0)
  pure ( info   ^. infoName
       , status ^. statusNumDocksDisabled
       )

queryStationStatusExpr :: Maybe Integer -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s), StationStatusT (QGenExpr QValueContext Postgres s))
queryStationStatusExpr limit = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status <- case limit of
    Just limit' -> limit_ limit' $ all_ (bikeshareDb ^. bikeshareStationStatus)
    Nothing     ->                 all_ (bikeshareDb ^. bikeshareStationStatus)
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info)
  pure (info, status)

queryStationIdExpr :: String -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s))
queryStationIdExpr station_name = do
  info <- all_ (bikeshareDb ^. bikeshareStationInformation)
  guard_ (_infoName info ==. val_ (Text.pack station_name))
  pure info

queryStationIdLikeExpr :: String -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s))
queryStationIdLikeExpr station_name = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  guard_ (_infoName info `like_` val_ (Text.pack station_name))
  pure info


-- | Expression to query the latest statuses not later than a given time for each station.
queryLatestStatusBetweenExpr :: UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QExpr Postgres s))
queryLatestStatusBetweenExpr earliestTime latestTime = do
  (stationId, maxTime) <-
    aggregate_ (\s -> ( group_ ((_unInformationStationId . _statusInfoId . _statusCommon)    s)
                      , max_   (s ^. statusLastReported)
                      )
               ) $
    filter_ (\ss -> between_ (ss ^. statusLastReported) (val_ earliestTime) (val_ latestTime)) $
    all_ (bikeshareDb ^. bikeshareStationStatus)

  join_'
    (bikeshareDb ^. bikeshareStationStatus)
    (\status ->
       sqlBool_ (between_ (status ^. statusLastReported) (val_ earliestTime) (val_ latestTime)) &&?.
       (stationId ==?. (_unInformationStationId . _statusInfoId . _statusCommon) status            ) &&?.
       (maxTime ==?. just_ (status ^. statusLastReported))
    )


-- | Query the latest status (within 24 hours prior to @latestTime@) and its matching
-- @station_information@ for every station in @station_lookup@.
--
-- Uses static @last_reported@ bounds for PostgreSQL partition pruning and @CROSS JOIN LATERAL@
-- with @ORDER BY last_reported DESC LIMIT 1@ so each station does a single backward index probe.
queryStationBefore :: Database :> es => UTCTime -> Eff es [(StationInformation, StationStatus)]
queryStationBefore latestTime = do
  let earliestTime = addUTCTime (-60 * 60 * 24) latestTime
      sql = fromString $
        "SELECT " <> stationInformationCols "si" <> ", " <> stationStatusCols "s" <> " \
        \FROM station_lookup sl \
        \CROSS JOIN LATERAL ( \
        \  SELECT " <> stationStatusCols "ss" <> " \
        \  FROM station_status ss \
        \  WHERE ss.info_station_id = sl.info_station_id \
        \    AND ss.last_reported >= ? \
        \    AND ss.last_reported <= ? \
        \  ORDER BY ss.last_reported DESC, ss.info_reported DESC \
        \  LIMIT 1 \
        \) s \
        \JOIN station_information si \
        \  ON si.station_id = s.info_station_id \
        \ AND si.reported = s.info_reported"
  map unStationInfoStatusRow <$> withDbConnection (\conn -> PG.query conn sql (earliestTime, latestTime))

-- | Expression to query the latest statuses not later than a given time for each station.
queryStationBeforeExpr :: UTCTime
                       -> Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationStatusT (QExpr Postgres s))
queryStationBeforeExpr latestTime = do
  -- Get latest statuses before the given time (excluding status records older than a day prior).
  status <- queryLatestStatusBetweenExpr (addUTCTime (-60*60*24) latestTime) latestTime

  -- Query all station information.
  info   <- -- lateral_ status $ \status' -> do
              related_ (bikeshareDb ^. bikeshareStationInformation) ((_statusInfoId . _statusCommon) status)
  guard_' ((_statusInfoId . _statusCommon) status `references_'` info)
  pure (info, status)

mkTime :: UTCTime -> QGenExpr ctxt Postgres s b
mkTime  = (`cast_` (DataType $ timestampType Nothing True)) . val_


-- | Internal row decoder for system status aggregate tuples.
newtype SystemStatusAggRow = SystemStatusAggRow
  { unSystemStatusAggRow :: (UTCTime, Int32, Int32, Int32, Int32, VehicleTypeCounts) }

instance PG.FromRow SystemStatusAggRow where
  fromRow = do
    t   <- PG.field
    ba  <- PG.field
    bd  <- PG.field
    da  <- PG.field
    dd  <- PG.field
    vta <- VehicleTypeMixin
      <$> PG.field <*> PG.field <*> PG.field <*> PG.field
      <*> PG.field <*> PG.field <*> PG.field <*> PG.field
      <*> PG.field <*> PG.field <*> PG.field
    pure $ SystemStatusAggRow (t, ba, bd, da, dd, vta)

-- | Query a single latest system-wide status snapshot using @station_lookup@ and
-- static partition-pruned exact-key lookups into @station_status@.
queryCurrentSystemStatusSnapshot :: Database :> es
                                 => Eff es (Maybe (UTCTime, Int32, Int32, Int32, Int32, VehicleTypeCounts))
queryCurrentSystemStatusSnapshot = withDbConnection $ \conn -> do
  maxRows :: [PG.Only (Maybe UTCTime)] <-
    PG.query_ conn "SELECT MAX(status_last_reported) FROM station_lookup"
  case maxRows of
    [PG.Only (Just maxT)] -> do
      let minT = addUTCTime (-60 * 60 * 24) maxT
          sql =
            "SELECT \
            \  MAX(s.last_reported), \
            \  COALESCE(SUM(s.num_bikes_available), 0)::int4, \
            \  COALESCE(SUM(s.num_bikes_disabled), 0)::int4, \
            \  COALESCE(SUM(s.num_docks_available), 0)::int4, \
            \  COALESCE(SUM(s.num_docks_disabled), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_boost), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_iconic), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_efit), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_efit_g5), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_chloe), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_cosmo), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_astro), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro_base), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro_connected), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_trailer), 0)::int4 \
            \FROM station_lookup sl \
            \JOIN station_status s \
            \  ON s.info_station_id = sl.info_station_id \
            \ AND s.info_reported   = sl.info_reported \
            \ AND s.last_reported   = sl.status_last_reported \
            \WHERE sl.status_last_reported >= ? \
            \  AND sl.status_last_reported <= ? \
            \  AND s.last_reported >= ? \
            \  AND s.last_reported <= ? \
            \HAVING COUNT(*) > 0"
      rows <- PG.query conn sql (minT, maxT, minT, maxT)
      pure $ unSystemStatusAggRow <$> listToMaybe rows
    _ -> pure Nothing

-- | Returns one row per time interval with system-wide summed availability across all stations.
--
-- Uses static partition-pruning @last_reported@ bounds over @[minStart, maxEnd)@ and
-- @CROSS JOIN LATERAL (... ORDER BY last_reported DESC LIMIT 1)@ driven by @station_lookup@.
querySystemStatusAtRangeQ :: Database :> es
                          => UTCTime -> UTCTime -> Integer
                          -> Eff es [( UTCTime
                                     , Int32, Int32, Int32, Int32
                                     , VehicleTypeCounts
                                     )]
querySystemStatusAtRangeQ start end increment =
  case generateTimeRange start end (fromIntegral increment) of
    [] -> pure []
    ends -> do
      let starts   = map (addUTCTime (-60 * fromIntegral increment)) ends
          minStart = minimum starts
          maxEnd   = maximum ends
          sql =
            "SELECT \
            \  iv.i_end, \
            \  COALESCE(SUM(s.num_bikes_available), 0)::int4, \
            \  COALESCE(SUM(s.num_bikes_disabled), 0)::int4, \
            \  COALESCE(SUM(s.num_docks_available), 0)::int4, \
            \  COALESCE(SUM(s.num_docks_disabled), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_boost), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_iconic), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_efit), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_efit_g5), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_chloe), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_cosmo), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_astro), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro_base), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_metro_connected), 0)::int4, \
            \  COALESCE(SUM(s.vehicle_types_available_trailer), 0)::int4 \
            \FROM unnest(?::timestamptz[], ?::timestamptz[]) AS iv(i_start, i_end) \
            \CROSS JOIN station_lookup sl \
            \CROSS JOIN LATERAL ( \
            \  SELECT \
            \    ss.num_bikes_available, \
            \    ss.num_bikes_disabled, \
            \    ss.num_docks_available, \
            \    ss.num_docks_disabled, \
            \    ss.vehicle_types_available_boost, \
            \    ss.vehicle_types_available_iconic, \
            \    ss.vehicle_types_available_efit, \
            \    ss.vehicle_types_available_efit_g5, \
            \    ss.vehicle_types_available_chloe, \
            \    ss.vehicle_types_available_cosmo, \
            \    ss.vehicle_types_available_astro, \
            \    ss.vehicle_types_available_metro, \
            \    ss.vehicle_types_available_metro_base, \
            \    ss.vehicle_types_available_metro_connected, \
            \    ss.vehicle_types_available_trailer \
            \  FROM station_status ss \
            \  WHERE ss.info_station_id = sl.info_station_id \
            \    AND ss.last_reported >= ? \
            \    AND ss.last_reported < ? \
            \    AND ss.last_reported >= iv.i_start \
            \    AND ss.last_reported < iv.i_end \
            \  ORDER BY ss.last_reported DESC \
            \  LIMIT 1 \
            \) s \
            \GROUP BY iv.i_end \
            \ORDER BY iv.i_end ASC"
      map unSystemStatusAggRow <$> withDbConnection (\conn ->
        PG.query conn sql (PG.PGArray starts, PG.PGArray ends, minStart, maxEnd))

{- Expression to query aggregate information from the latest statuses not later than a given time for each station.

>>> (runPgDebug "haskbike" . runSelectReturningList . selectWith) $
      querySystemStatusAtRangeExpr
      (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 00 00)))
      (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 45 00)))
      (minsPerHourlyInterval 4) -- 15 minutes
[ (2023-10-27 06:00:00 UTC, Just 5998, Just 301, Just 7216, Just 69, Just 5742, Just 70, Just 186)
, (2023-10-27 06:15:00 UTC, Just 5991, Just 304, Just 7221, Just 69, Just 5731, Just 70, Just 190)
, (2023-10-27 06:30:00 UTC, Just 6004, Just 296, Just 7192, Just 70, Just 5739, Just 70, Just 195)
, (2023-10-27 06:45:00 UTC, Just 6023, Just 285, Just 7186, Just 68, Just 5755, Just 73, Just 195)
]
-}
querySystemStatusAtRangeExpr :: UTCTime -> UTCTime -> Integer -> With Postgres BikeshareDb (Q Postgres
                    BikeshareDb
                    s
                    (QGenExpr QValueContext Postgres s UTCTime,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     ( ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     , ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     , ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     )))
querySystemStatusAtRangeExpr earliestTime latestTime interval = do
  let rangeEnds = generateTimeRange earliestTime latestTime (fromIntegral interval)
      minStart  = addUTCTime (-60 * fromIntegral interval) earliestTime
  timeIntervals <- selecting $
    values_ $ map (\t -> (mkTime (addUTCTime (-60 * fromIntegral interval) t), mkTime t)) rangeEnds

  pure $ aggregate_ (\(i, s) -> ( group_ i
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumBikesAvailable)))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumBikesDisabled )))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumDocksAvailable)))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumDocksDisabled )))
                                , ( ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableBoost         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableIconic        )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableEfit          )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableEfitG5        )))
                                    )
                                  , ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableChloe         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableCosmo         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableAstro         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetro         )))
                                    )
                                  , ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetroBase     )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetroConnected)))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableTrailer       )))
                                    )
                                  )
                                ) ) $ do
    intervals' <- reuse timeIntervals
    latestStatusKeys <-
      aggregate_ (\(i, s) -> ( group_ (snd i)
                             , group_ ((_unInformationStationId . _statusInfoId . _statusCommon) s)
                             , maxOver_ distinctInGroup_ (s ^. statusLastReported) `filterWhere_` uncurry (between_ (s ^. statusLastReported)) i
                             )
                 ) $ do
      intervals <- reuse timeIntervals
      statuses' <- join_ (bikeshareDb ^. bikeshareStationStatus)
                (\status -> (status ^. statusLastReported) >=. val_ minStart &&.
                            (status ^. statusLastReported) <.  val_ latestTime &&.
                            (status ^. statusLastReported) >=. fst intervals &&.
                            (status ^. statusLastReported) <.  snd intervals)
      guard_ (uncurry (between_ (statuses' ^. statusLastReported)) intervals)
      pure (intervals, statuses')

    latestStatuses <- join_' (bikeshareDb ^. bikeshareStationStatus)
                      (\status -> sqlBool_ ((status ^. statusLastReported) >=. val_ minStart &&. (status ^. statusLastReported) <. val_ latestTime) &&?.
                                  (_unInformationStationId . _statusInfoId . _statusCommon) status ==?. (latestStatusKeys ^. _2) &&?.
                                  just_ (status ^. statusLastReported) ==?. (latestStatusKeys ^. _3))
    intervals <- reuse timeIntervals

    guard_ (latestStatusKeys ^. _1 ==. snd intervals' &&.
            (_unInformationStationId . _statusInfoId . _statusCommon) latestStatuses ==. latestStatusKeys ^. _2 &&.
            uncurry (between_ (latestStatuses ^. statusLastReported)) intervals)
    pure (snd intervals, latestStatuses)


-- * Integrals of fields.

-- Run with:
--   withPostgres $ runSelectReturningList $ selectWith $ integrateColumns (StatusVariationQuery (Just (7001)) [EarliestTime (UTCTime (fromGregorian 2023 11 18) (timeOfDayToTime midnight)), LatestTime (UTCTime (fromGregorian 2023 11 19) (timeOfDayToTime midnight))])
-- | Query the number of charging events for a station (returning status record and tuples of (dDisabled, dEfit, dEfitG5, sumDisabled, sumEfit, sumEfitG5).
integrateColumns :: be ~ Postgres
                 => StatusVariationQuery
                 -> With
                      be
                      BikeshareDb
                      (Q be BikeshareDb s
                        ( QGenExpr QValueContext be s Int32
                        , QGenExpr QValueContext be s Bool    -- ^ Charging station
                        , QGenExpr QValueContext be s Int32   -- ^ Station capacity
                        , QGenExpr QValueContext be s Int32   -- ^ Total seconds
                        , ( QGenExpr QValueContext be s Int32 -- ^ Integral of number of bikes available (sum of (time delta * bikes available) over rows)
                          , QGenExpr QValueContext be s Int32 -- ^ Integral of number of bikes disabled  (sum of (time delta * bikes disabled)  over rows)
                          , QGenExpr QValueContext be s Int32 -- ^ Integral of number of docks available (sum of (time delta * docks available) over rows)
                          , QGenExpr QValueContext be s Int32 -- ^ Integral of number of docks disabled  (sum of (time delta * docks disabled)  over rows)
                        )
                        , ( ( QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            )
                          , ( QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            )
                          , ( QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            , QGenExpr QValueContext be s Int32
                            )
                          )
                        )
                      )
integrateColumns variation = do
  -- Lag expression: single CTE projecting only needed columns, no redundant second window or third CTE.
  lagged <- selecting $ do
    let statusForStation = filter_ (filterFor_ variation)
                                   (all_ (bikeshareDb ^. bikeshareStationStatus))
      in withWindow_ (\row -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) row)) (orderPartitionBy_ ((asc_ . _statusLastReported . _statusCommon) row)) noBounds_)
                     (\row w ->
                        ( (_unInformationStationId . _statusInfoId . _statusCommon) row
                        , row ^. statusLastReported
                        , lagWithDefault_ (row ^. statusLastReported) (val_ (1 :: Integer)) (row ^. statusLastReported) `over_` w
                        , ( row ^. statusNumBikesAvailable
                          , row ^. statusNumBikesDisabled
                          , row ^. statusNumDocksAvailable
                          , row ^. statusNumDocksDisabled
                          )
                        , ( ( row ^. vehicleTypesAvailableBoost
                            , row ^. vehicleTypesAvailableIconic
                            , row ^. vehicleTypesAvailableEfit
                            , row ^. vehicleTypesAvailableEfitG5
                            )
                          , ( row ^. vehicleTypesAvailableChloe
                            , row ^. vehicleTypesAvailableCosmo
                            , row ^. vehicleTypesAvailableAstro
                            , row ^. vehicleTypesAvailableMetro
                            )
                          , ( row ^. vehicleTypesAvailableMetroBase
                            , row ^. vehicleTypesAvailableMetroConnected
                            , row ^. vehicleTypesAvailableTrailer
                            )
                          )
                        )
                     ) statusForStation

  pure $ do
    chargingsSum <-
      aggregate_ (\( stationId
                   , curLastReported
                   , prevLastReported
                   , ( ba, bd, da, dd )
                   , ( ( b, i, e, eg )
                     , ( ch, co, a, m )
                     , ( mb, mc, tr )
                     )
                   ) ->
                     let dt = as_ @Int32 (timeDelta curLastReported prevLastReported)
                     in ( group_       stationId
                        , fromMaybe_ 0 (sum_ dt)
                        , ( fromMaybe_ 0 (sum_ (ba * dt))
                          , fromMaybe_ 0 (sum_ (bd * dt))
                          , fromMaybe_ 0 (sum_ (da * dt))
                          , fromMaybe_ 0 (sum_ (dd * dt))
                          )
                        , ( ( fromMaybe_ 0 (sum_ (b  * dt))
                            , fromMaybe_ 0 (sum_ (i  * dt))
                            , fromMaybe_ 0 (sum_ (e  * dt))
                            , fromMaybe_ 0 (sum_ (eg * dt))
                            )
                          , ( fromMaybe_ 0 (sum_ (ch * dt))
                            , fromMaybe_ 0 (sum_ (co * dt))
                            , fromMaybe_ 0 (sum_ (a  * dt))
                            , fromMaybe_ 0 (sum_ (m  * dt))
                            )
                          , ( fromMaybe_ 0 (sum_ (mb * dt))
                            , fromMaybe_ 0 (sum_ (mc * dt))
                            , fromMaybe_ 0 (sum_ (tr * dt))
                            )
                          )
                        )
                 ) (reuse lagged)

    info <- all_ (bikeshareDb ^. bikeshareStationInformation)
    guard_ ((chargingsSum ^. _1) ==. _infoStationId info &&. _infoActive info ==. val_ True)

    pure ( chargingsSum ^. _1            -- Station ID
         , info ^. infoIsChargingStation -- Is charging station
         , info ^. infoCapacity          -- Station capacity
         , chargingsSum ^. _2            -- Total seconds
         , chargingsSum ^. _3            -- Integrals of (bikes available, bikes disabled, docks available, docks disabled)
         , chargingsSum ^. _4            -- Integrals of (iconic available, efit available, efit g5 available)
         )

-- | Get the latest status records for each station.
-- queryLatestStatuses :: be ~ Postgres
--                     => With be BikeshareDb
--                     (Q be BikeshareDb s (StationInformationT (QExpr be s), StationStatusT (QGenExpr QValueContext be s)))
queryLatestStatuses :: Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s), StationStatusT (QExpr Postgres s))
queryLatestStatuses = do
  info    <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status  <- filter_ (\s -> s ^. statusLastReported >=. (daysAgo_ . val_ . DaysAgo) (1 :: Int32)
                        &&. s ^. statusLastReported <=. (daysAgo_ . val_ . DaysAgo) (-1 :: Int32)) $
             all_ (bikeshareDb ^. bikeshareStationStatus)
  station <- all_ (bikeshareDb ^. bikeshareStationLookup)

  guard_' ( _stnLookup station                       `references_'` status &&?.
           (_unStatusStationId . _stnLookup) station `references_'` info
          )
  pure (info, status)

-- | Get the latest status records for each station.
queryLatestSystemInfoE :: be ~ Postgres
                       => With be BikeshareDb
                       (Q be BikeshareDb s (SystemInformationCountT (QGenExpr QValueContext Postgres s)))
queryLatestSystemInfoE = do
  sysInfoCte <- selecting $
    Pg.pgNubBy_ (\cnt -> (_sysInfCntStationCount cnt, _sysInfCntMechanicalCount cnt, _sysInfCntEbikeCount cnt)) $
    orderBy_ (asc_ . (_sysInfKeyReported . _sysInfCntKey))
    (all_ (bikeshareDb ^. bikeshareSystemInformationCount))

  pure $ reuse sysInfoCte

-- | Time-bounded variant of 'queryLatestSystemInfoE'. Filters
-- @system_information_count@ to rows whose @reported@ falls in
-- @[start, end]@ before deduping unique count tuples. The bound predicate
-- is sargable on @reported@ so it benefits from a btree index on that
-- column (see @extraSystemInformationCountIndexMigrations@).
queryLatestSystemInfoBetweenE :: be ~ Postgres
                              => UTCTime -> UTCTime
                              -> With be BikeshareDb
                              (Q be BikeshareDb s (SystemInformationCountT (QGenExpr QValueContext Postgres s)))
queryLatestSystemInfoBetweenE startT endT = do
  sysInfoCte <- selecting $
    Pg.pgNubBy_ (\cnt -> (_sysInfCntStationCount cnt, _sysInfCntMechanicalCount cnt, _sysInfCntEbikeCount cnt)) $
    orderBy_ (asc_ . (_sysInfKeyReported . _sysInfCntKey)) $
    filter_ (\cnt -> between_ (_sysInfKeyReported (_sysInfCntKey cnt))
                              (val_ startT) (val_ endT)) $
    all_ (bikeshareDb ^. bikeshareSystemInformationCount)

  pure $ reuse sysInfoCte

-- | Get the latest query logs for each endpoint.
queryLatestQueryLogs :: Database :> es => Eff es [QueryLog]
queryLatestQueryLogs = withPostgres . runSelectReturningList $ select $ queryLatestQueryLogsE


queryLatestQueryLogsE :: Q Postgres BikeshareDb s (QueryLogT (QGenExpr QValueContext Postgres s))
queryLatestQueryLogsE =
  -- TODO: could consider using Template Haskell here, but I'm not that fancy.
  let
    -- Query latest for each endpoint.
    latestVersions           = latestQueryForEP VersionsEP
    latestVehicleTypes       = latestQueryForEP VehicleTypesEP
    latestStationInfo        = latestQueryForEP StationInformationEP
    latestStationStatus      = latestQueryForEP StationStatusEP
    latestSystemRegions      = latestQueryForEP SystemRegionsEP
    latestSystemInfo         = latestQueryForEP SystemInformationEP
    latestSystemPricingPlans = latestQueryForEP SystemPricingPlansEP
  in
    -- Union all latest queries. This allows the index to do the heavy lifting (~100ms query) versus doing a full table scan (>10s).
    latestVersions      `unionAll_`
    latestVehicleTypes  `unionAll_`
    latestStationInfo   `unionAll_`
    latestStationStatus `unionAll_`
    latestSystemRegions `unionAll_`
    latestSystemInfo    `unionAll_`
    latestSystemPricingPlans
  where
    latestQueryForEP ep =
        limit_ 1 $                                                          -- Only return 1 row per endpoint.
        filter_ (\q -> _queryLogEndpoint q ==. val_ ep) $                   -- Filter by given endpoint.
        orderBy_ (\q -> (desc_ (_queryLogTime q), desc_ (_queryLogId q))) $ -- Order by time and ID.
        all_ (bikeshareDb ^. bikeshareQueryLog)


-- | Expression to get the latest query logs for each endpoint. Variant of 'queryLatestQueryLogsE' that uses 'Pg.pgNubBy_' (instead of a CTE with 'rank_').
queryLatestQueryLogsNubE :: Q Postgres BikeshareDb s (QueryLogT (QGenExpr QValueContext Postgres s))
queryLatestQueryLogsNubE =
  Pg.pgNubBy_ _queryLogEndpoint $
  orderBy_ (asc_ . _queryLogEndpoint) $
  all_ (bikeshareDb ^. bikeshareQueryLog)


-- | Get the latest query logs for each endpoint.
queryLatestInfo :: be ~ Postgres
                      => With be BikeshareDb
                      (Q be BikeshareDb s
                       (StationInformationT (QExpr be s)))
queryLatestInfo = do
  ranked <- selecting $ do
    withWindow_ (\row -> frame_ (partitionBy_ (_infoStationId row)) (orderPartitionBy_ (desc_ (_infoReported row), desc_ (_infoId row))) noBounds_)
                (\row w -> ( row
                           , rank_ `over_` w
                           )
                ) (all_ (bikeshareDb ^. bikeshareStationInformation))
  pure $ do
    partitioned <- reuse ranked
    guard_ (partitioned ^. _2 ==. 1) -- Is max rank (latest record in partition)
    pure (partitioned ^. _1)

queryLatestInfoBefore :: (be ~ Postgres, ctx ~ QValueContext, db ~ BikeshareDb, expr ~ QGenExpr)
                      => UTCTime
                      -> With be db (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
queryLatestInfoBefore t = do
  ranked <- selecting $ do
    withWindow_ (\row -> frame_ (partitionBy_ (_infoStationId row)) (orderPartitionBy_ (desc_ (_infoReported row), desc_ (_infoId row))) noBounds_)
                (\row w -> ( row
                           , rank_ `over_` w
                           )
                ) $
      filter_' (\inf -> sqlBool_ (_infoReported inf  <=. val_ t)
               ) (all_ (bikeshareDb ^. bikeshareStationInformation))
  pure $ do
    info <- filter_ (\inf -> inf ^. _2 ==. val_ 1) (reuse ranked)
    pure (info ^. _1)

queryLatestStatusLookup :: Maybe DaysAgo -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s)))
queryLatestStatusLookup days = do
  status <- selecting $ maybeFilterDaysAgo statusLastReported days $ all_ (bikeshareDb ^. bikeshareStationStatus)
  statusLookup <- selecting $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    status' <- reuse status
    statusLookup' <- reuse statusLookup
    guard_' (_stnLookup statusLookup' `references_'` status')
    pure status'

queryLatestInfoLookup :: Maybe DaysAgo -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
queryLatestInfoLookup days = do
  info    <- selecting $ all_ (bikeshareDb ^. bikeshareStationInformation)
  station <- selecting $ maybeFilterDaysAgo (to (_unStatusLastReported . _stnLookup)) days $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    info' <- reuse info
    station' <- reuse station
    guard_' ((_unStatusStationId . _stnLookup) station' `references_'` info')
    pure info'

-- | If 'days' is Nothing, don't filter. Otherwise, filter such that 'reportedField' is within
-- @[NOW() - days, NOW() + 1 day]@ so PostgreSQL prunes both historical and future partitions.
maybeFilterDaysAgo :: Getting (QGenExpr QValueContext Postgres s1 UTCTime) s2 (QGenExpr QValueContext Postgres s1 UTCTime) -> Maybe DaysAgo -> Q Postgres db s1 s2 -> Q Postgres db s1 s2
maybeFilterDaysAgo reportedField (Just days) =
  filter_ (\s -> s ^. reportedField >=. (daysAgo_ . val_) days
             &&. s ^. reportedField <=. (daysAgo_ . val_ . DaysAgo) (-1 :: Int32))
maybeFilterDaysAgo _ Nothing                 = id

-- | Query charging infrastructure at given time.
--
-- Uses a recursive-CTE loose index scan over distinct @station_id@ values in @station_information@
-- combined with @CROSS JOIN LATERAL (... ORDER BY reported DESC, id DESC LIMIT 1)@ and an outer
-- @WHERE si.is_charging_station = true@ filter. This avoids scanning 5.65M inactive history rows,
-- works even when @station_lookup@ is empty, and accurately excludes stations that were later
-- converted away from charging.
queryChargingInfrastructure :: Database :> es
                            => UTCTime
                            -> Eff es (Maybe (Int32, Int32))
queryChargingInfrastructure atTime =
  withDbConnection $ \conn -> do
    rows :: [(Int32, Int32)] <- PG.query conn sql (PG.Only atTime)
    pure (listToMaybe rows)
  where
    sql =
      "WITH RECURSIVE sids AS ( \
      \  (SELECT station_id FROM station_information ORDER BY station_id ASC LIMIT 1) \
      \  UNION ALL \
      \  (SELECT ( \
      \     SELECT si2.station_id \
      \     FROM station_information si2 \
      \     WHERE si2.station_id > sids.station_id \
      \     ORDER BY si2.station_id ASC \
      \     LIMIT 1 \
      \   ) \
      \   FROM sids \
      \   WHERE sids.station_id IS NOT NULL) \
      \) \
      \SELECT \
      \  COUNT(*)::int4, \
      \  COALESCE(SUM(si.capacity), 0)::int4 \
      \FROM sids \
      \CROSS JOIN LATERAL ( \
      \  SELECT info.capacity, info.is_charging_station \
      \  FROM station_information info \
      \  WHERE info.station_id = sids.station_id \
      \    AND info.reported <= ? \
      \  ORDER BY info.reported DESC, info.id DESC \
      \  LIMIT 1 \
      \) si \
      \WHERE sids.station_id IS NOT NULL \
      \  AND si.is_charging_station = true"

-- | Expression to query charging infrastructure at given time.
queryChargingInfrastructureE :: (be ~ Postgres, ctx ~ QValueContext, db ~ BikeshareDb, expr ~ QGenExpr)
                            => UTCTime
                            -> With be db (Q be db s (expr ctx be s Int32, expr ctx be s Int32))
                            -- ^ (Maybe) a tuple of (number of charging stations, number of charging docks)
queryChargingInfrastructureE t = do
  ranked <- selecting $ do
    withWindow_ (\row -> frame_ (partitionBy_ (_infoStationId row)) (orderPartitionBy_ (desc_ (_infoReported row), desc_ (_infoId row))) noBounds_)
                (\row w -> ( row
                           , rank_ `over_` w
                           )
                ) $
      filter_' (\inf -> sqlBool_ (_infoReported inf  <=. val_ t) &&?.
                        (_infoIsChargingStation inf ==?. val_ True)
               ) (all_ (bikeshareDb ^. bikeshareStationInformation))
  pure $
    aggregate_ (\(inf, _rank) -> ( as_ @Int32 countAll_
                                 , fromMaybe_ 0 (sum_ (_infoCapacity inf))
                                 )
               ) $
    filter_ (\inf -> inf ^. _2 ==. val_ 1) (reuse ranked)
