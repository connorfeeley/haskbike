{-# LANGUAGE AllowAmbiguousTypes       #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE Rank2Types                #-}

-- Signatures of beam-related functions are incredibly verbose, so let's settle for partial type signatures.
-- Sometimes it is straight up impossible to write the types down because of ambiguous types.
{-# OPTIONS_GHC -fno-warn-partial-type-signatures -fno-warn-missing-signatures #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}
{-# LANGUAGE PartialTypeSignatures     #-}

-- | This module contains operations to query the number of dockings and undockings for a station.

module Haskbike.Database.Operations.Dockings
     ( queryChargingEventsCount
     , queryChargingEventsTotal
     , queryDockingEventsCount
     , queryDockingEventsTotal
     ) where


import           Data.Int                                    ( Int32 )
import           Data.Maybe                                  ( fromMaybe, listToMaybe )
import           Data.String                                 ( fromString )

import qualified Database.PostgreSQL.Simple                  as PG
import qualified Database.PostgreSQL.Simple.FromRow          as PG
import qualified Database.PostgreSQL.Simple.ToField          as PG

import           Effectful

import           Haskbike.API.VehicleType
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Operations.Utils          ( buildStatusVariationWhere, latestThresholdTime,
                                                               stationInformationCols, stationInformationRowParser )
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Effects.Database                   ( Database, withDbConnection )


-- | Internal row decoder for per-station docking/undocking counts.
newtype DockingEventsRow = DockingEventsRow
  { unDockingEventsRow :: (StationInformation, [Int32], [Int32]) }

instance PG.FromRow DockingEventsRow where
  fromRow = do
    info <- stationInformationRowParser
    un <- sequence (replicate 11 PG.field)
    dk <- sequence (replicate 11 PG.field)
    pure $ DockingEventsRow (info, un, dk)

-- | Internal row decoder for 1-row system-wide docking/undocking totals.
data DockingTotalsRow = DockingTotalsRow [Int32] [Int32]

instance PG.FromRow DockingTotalsRow where
  fromRow = do
    un <- sequence (replicate 11 PG.field)
    dk <- sequence (replicate 11 PG.field)
    pure $ DockingTotalsRow un dk

-- | Internal row decoder for per-station charging event counts.
newtype ChargingEventsRow = ChargingEventsRow
  { unChargingEventsRow :: (StationInformation, Int32, Int32, Int32, Int32, Int32, Int32) }

instance PG.FromRow ChargingEventsRow where
  fromRow = do
    info  <- stationInformationRowParser
    tot   <- PG.field
    efit  <- PG.field
    g5    <- PG.field
    cosmo <- PG.field
    ast   <- PG.field
    met   <- PG.field
    pure $ ChargingEventsRow (info, tot, efit, g5, cosmo, ast, met)

allVehicleTypes :: [TorontoVehicleType]
allVehicleTypes =
  [ Boost, Iconic, EFit, EFitG5, CHLOE, Cosmo, Astro, Metro, MetroBase, MetroConnected, Trailer ]

dockingLaggedCteSql :: String -> String
dockingLaggedCteSql whereClause =
  "WITH lagged AS ( \
  \  SELECT \
  \    s.info_station_id, \
  \    s.vehicle_types_available_boost - LAG(s.vehicle_types_available_boost, 1, s.vehicle_types_available_boost) OVER w AS d_boost, \
  \    s.vehicle_types_available_iconic - LAG(s.vehicle_types_available_iconic, 1, s.vehicle_types_available_iconic) OVER w AS d_iconic, \
  \    s.vehicle_types_available_efit - LAG(s.vehicle_types_available_efit, 1, s.vehicle_types_available_efit) OVER w AS d_efit, \
  \    s.vehicle_types_available_efit_g5 - LAG(s.vehicle_types_available_efit_g5, 1, s.vehicle_types_available_efit_g5) OVER w AS d_efit_g5, \
  \    s.vehicle_types_available_chloe - LAG(s.vehicle_types_available_chloe, 1, s.vehicle_types_available_chloe) OVER w AS d_chloe, \
  \    s.vehicle_types_available_cosmo - LAG(s.vehicle_types_available_cosmo, 1, s.vehicle_types_available_cosmo) OVER w AS d_cosmo, \
  \    s.vehicle_types_available_astro - LAG(s.vehicle_types_available_astro, 1, s.vehicle_types_available_astro) OVER w AS d_astro, \
  \    s.vehicle_types_available_metro - LAG(s.vehicle_types_available_metro, 1, s.vehicle_types_available_metro) OVER w AS d_metro, \
  \    s.vehicle_types_available_metro_base - LAG(s.vehicle_types_available_metro_base, 1, s.vehicle_types_available_metro_base) OVER w AS d_metro_base, \
  \    s.vehicle_types_available_metro_connected - LAG(s.vehicle_types_available_metro_connected, 1, s.vehicle_types_available_metro_connected) OVER w AS d_metro_connected, \
  \    s.vehicle_types_available_trailer - LAG(s.vehicle_types_available_trailer, 1, s.vehicle_types_available_trailer) OVER w AS d_trailer \
  \  FROM station_status s \
  \  WHERE " <> whereClause <> " \
  \  WINDOW w AS (PARTITION BY s.info_station_id ORDER BY s.last_reported ASC, s.info_reported ASC) \
  \)"

dockingAggColsSql :: String
dockingAggColsSql =
  "COALESCE(SUM(d_boost)           FILTER (WHERE d_boost < 0), 0)::int4 AS un_boost, \
  \COALESCE(SUM(d_iconic)          FILTER (WHERE d_iconic < 0), 0)::int4 AS un_iconic, \
  \COALESCE(SUM(d_efit)            FILTER (WHERE d_efit < 0), 0)::int4 AS un_efit, \
  \COALESCE(SUM(d_efit_g5)         FILTER (WHERE d_efit_g5 < 0), 0)::int4 AS un_efit_g5, \
  \COALESCE(SUM(d_chloe)           FILTER (WHERE d_chloe < 0), 0)::int4 AS un_chloe, \
  \COALESCE(SUM(d_cosmo)           FILTER (WHERE d_cosmo < 0), 0)::int4 AS un_cosmo, \
  \COALESCE(SUM(d_astro)           FILTER (WHERE d_astro < 0), 0)::int4 AS un_astro, \
  \COALESCE(SUM(d_metro)           FILTER (WHERE d_metro < 0), 0)::int4 AS un_metro, \
  \COALESCE(SUM(d_metro_base)      FILTER (WHERE d_metro_base < 0), 0)::int4 AS un_metro_base, \
  \COALESCE(SUM(d_metro_connected) FILTER (WHERE d_metro_connected < 0), 0)::int4 AS un_metro_connected, \
  \COALESCE(SUM(d_trailer)         FILTER (WHERE d_trailer < 0), 0)::int4 AS un_trailer, \
  \COALESCE(SUM(d_boost)           FILTER (WHERE d_boost > 0), 0)::int4 AS dk_boost, \
  \COALESCE(SUM(d_iconic)          FILTER (WHERE d_iconic > 0), 0)::int4 AS dk_iconic, \
  \COALESCE(SUM(d_efit)            FILTER (WHERE d_efit > 0), 0)::int4 AS dk_efit, \
  \COALESCE(SUM(d_efit_g5)         FILTER (WHERE d_efit_g5 > 0), 0)::int4 AS dk_efit_g5, \
  \COALESCE(SUM(d_chloe)           FILTER (WHERE d_chloe > 0), 0)::int4 AS dk_chloe, \
  \COALESCE(SUM(d_cosmo)           FILTER (WHERE d_cosmo > 0), 0)::int4 AS dk_cosmo, \
  \COALESCE(SUM(d_astro)           FILTER (WHERE d_astro > 0), 0)::int4 AS dk_astro, \
  \COALESCE(SUM(d_metro)           FILTER (WHERE d_metro > 0), 0)::int4 AS dk_metro, \
  \COALESCE(SUM(d_metro_base)      FILTER (WHERE d_metro_base > 0), 0)::int4 AS dk_metro_base, \
  \COALESCE(SUM(d_metro_connected) FILTER (WHERE d_metro_connected > 0), 0)::int4 AS dk_metro_connected, \
  \COALESCE(SUM(d_trailer)         FILTER (WHERE d_trailer > 0), 0)::int4 AS dk_trailer"

-- | Query the number of dockings and undockings for each matching station.
--
-- Projects only the 11 vehicle-type columns into the window sort and resolves
-- each station's latest 'StationInformation' via @CROSS JOIN LATERAL (... LIMIT 1)@
-- on @station_information_station_id_reported_id_desc_idx@ instead of scanning all
-- 5.65M historical rows.
queryDockingEventsCount :: Database :> es
                        => StatusVariationQuery -> Eff es [DockingEventsCount]
queryDockingEventsCount variation = do
  let (whereClause, whereParams) = buildStatusVariationWhere "s" variation
      (infoBoundSql, infoParams) = case latestThresholdTime variation of
        Just latestT -> (" AND info.reported <= ?", [PG.toField latestT])
        Nothing      -> ("", [])
      sql = fromString $
        dockingLaggedCteSql whereClause <> ", \
        \agg AS ( \
        \  SELECT info_station_id, " <> dockingAggColsSql <> " \
        \  FROM lagged \
        \  GROUP BY info_station_id \
        \) \
        \SELECT " <> stationInformationCols "si" <> ", \
        \  agg.un_boost, agg.un_iconic, agg.un_efit, agg.un_efit_g5, \
        \  agg.un_chloe, agg.un_cosmo, agg.un_astro, agg.un_metro, \
        \  agg.un_metro_base, agg.un_metro_connected, agg.un_trailer, \
        \  agg.dk_boost, agg.dk_iconic, agg.dk_efit, agg.dk_efit_g5, \
        \  agg.dk_chloe, agg.dk_cosmo, agg.dk_astro, agg.dk_metro, \
        \  agg.dk_metro_base, agg.dk_metro_connected, agg.dk_trailer \
        \FROM agg \
        \CROSS JOIN LATERAL ( \
        \  SELECT " <> stationInformationCols "info" <> " \
        \  FROM station_information info \
        \  WHERE info.station_id = agg.info_station_id" <> infoBoundSql <> " \
        \  ORDER BY info.reported DESC, info.id DESC \
        \  LIMIT 1 \
        \) si"
  rows <- withDbConnection $ \conn ->
    PG.query conn sql (whereParams <> infoParams)
  pure $ map (toDockingEventsCount . unDockingEventsRow) rows
  where
    toDockingEventsCount
      ( station
      , [boostUn, iconicUn, efitUn, efitG5Un, chloeUn, cosmoUn, astroUn, metroUn, metroBaseUn, metroConnectedUn, trailerUn]
      , [boostDk, iconicDk, efitDk, efitG5Dk, chloeDk, cosmoDk, astroDk, metroDk, metroBaseDk, metroConnectedDk, trailerDk]
      ) = DockingEventsCount station variation
            (EventsCountResult Boost          (fromIntegral boostUn)          (fromIntegral boostDk))
            (EventsCountResult Iconic         (fromIntegral iconicUn)         (fromIntegral iconicDk))
            (EventsCountResult EFit           (fromIntegral efitUn)           (fromIntegral efitDk))
            (EventsCountResult EFitG5         (fromIntegral efitG5Un)         (fromIntegral efitG5Dk))
            (EventsCountResult CHLOE          (fromIntegral chloeUn)          (fromIntegral chloeDk))
            (EventsCountResult Cosmo          (fromIntegral cosmoUn)          (fromIntegral cosmoDk))
            (EventsCountResult Astro          (fromIntegral astroUn)          (fromIntegral astroDk))
            (EventsCountResult Metro          (fromIntegral metroUn)          (fromIntegral metroDk))
            (EventsCountResult MetroBase      (fromIntegral metroBaseUn)      (fromIntegral metroBaseDk))
            (EventsCountResult MetroConnected (fromIntegral metroConnectedUn) (fromIntegral metroConnectedDk))
            (EventsCountResult Trailer        (fromIntegral trailerUn)        (fromIntegral trailerDk))
    toDockingEventsCount (station, _, _) =
      DockingEventsCount station variation
        (EventsCountResult Boost 0 0) (EventsCountResult Iconic 0 0) (EventsCountResult EFit 0 0)
        (EventsCountResult EFitG5 0 0) (EventsCountResult CHLOE 0 0) (EventsCountResult Cosmo 0 0)
        (EventsCountResult Astro 0 0) (EventsCountResult Metro 0 0) (EventsCountResult MetroBase 0 0)
        (EventsCountResult MetroConnected 0 0) (EventsCountResult Trailer 0 0)

-- | System-wide (or single-station) 1-row aggregate docking/undocking totals across all
-- 11 vehicle types, without joining @station_information@ or decoding per-station rows.
queryDockingEventsTotal :: Database :> es
                        => StatusVariationQuery -> Eff es [EventsCountResult]
queryDockingEventsTotal variation = do
  let (whereClause, whereParams) = buildStatusVariationWhere "s" variation
      sql = fromString $
        dockingLaggedCteSql whereClause <> " \
        \SELECT " <> dockingAggColsSql <> " \
        \FROM lagged"
  rows <- withDbConnection $ \conn ->
    PG.query conn sql whereParams
  pure $ case listToMaybe rows of
    Just (DockingTotalsRow uns dks) ->
      zipWith3 (\vt u d -> EventsCountResult vt (fromIntegral u) (fromIntegral d)) allVehicleTypes uns dks
    Nothing ->
      map (\vt -> EventsCountResult vt 0 0) allVehicleTypes


---------------------------------

chargingLaggedCteSql :: String -> String
chargingLaggedCteSql whereClause =
  "lagged AS ( \
  \  SELECT \
  \    s.info_station_id, \
  \    s.num_bikes_disabled - LAG(s.num_bikes_disabled, 1, s.num_bikes_disabled) OVER w AS d_disabled, \
  \    s.vehicle_types_available_efit - LAG(s.vehicle_types_available_efit, 1, s.vehicle_types_available_efit) OVER w AS d_efit, \
  \    s.vehicle_types_available_efit_g5 - LAG(s.vehicle_types_available_efit_g5, 1, s.vehicle_types_available_efit_g5) OVER w AS d_efit_g5, \
  \    s.vehicle_types_available_cosmo - LAG(s.vehicle_types_available_cosmo, 1, s.vehicle_types_available_cosmo) OVER w AS d_cosmo, \
  \    s.vehicle_types_available_astro - LAG(s.vehicle_types_available_astro, 1, s.vehicle_types_available_astro) OVER w AS d_astro, \
  \    s.vehicle_types_available_metro - LAG(s.vehicle_types_available_metro, 1, s.vehicle_types_available_metro) OVER w AS d_metro \
  \  FROM station_status s \
  \  WHERE s.info_station_id IN (SELECT station_id FROM charging_stations) \
  \    AND " <> whereClause <> " \
  \  WINDOW w AS (PARTITION BY s.info_station_id ORDER BY s.last_reported ASC, s.info_reported ASC) \
  \)"

chargingAggColsSql :: String
chargingAggColsSql =
  "COALESCE(SUM(d_disabled) FILTER (WHERE d_disabled < 0 AND (d_efit > 0 OR d_efit_g5 > 0 OR d_cosmo > 0 OR d_astro > 0 OR d_metro > 0)), 0)::int4 AS total_disabled, \
  \COALESCE(SUM(d_efit)     FILTER (WHERE d_disabled < 0 AND d_efit > 0), 0)::int4 AS c_efit, \
  \COALESCE(SUM(d_efit_g5)  FILTER (WHERE d_disabled < 0 AND d_efit_g5 > 0), 0)::int4 AS c_efit_g5, \
  \COALESCE(SUM(d_cosmo)    FILTER (WHERE d_disabled < 0 AND d_cosmo > 0), 0)::int4 AS c_cosmo, \
  \COALESCE(SUM(d_astro)    FILTER (WHERE d_disabled < 0 AND d_astro > 0), 0)::int4 AS c_astro, \
  \COALESCE(SUM(d_metro)    FILTER (WHERE d_disabled < 0 AND d_metro > 0), 0)::int4 AS c_metro"

-- | Query the number of charging events per active charging station.
--
-- Pre-filters to active charging stations first (~56 stations vs ~1,169 total)
-- so @station_status@ scanning and window sorting only touch charging stations.
--
-- Returns 7-tuple per row: (StationInformation, totalDisabledChange, dEFit, dEFitG5, dCosmo, dAstro, dMetro).
-- CHLOE is mechanical and not tracked here. Boost is treated as mechanical for charging purposes (matches existing API behaviour).
queryChargingEventsCount :: Database :> es
                         => StatusVariationQuery
                         -> Eff es [(StationInformation, Int32, Int32, Int32, Int32, Int32, Int32)]
queryChargingEventsCount variation = do
  let (csSidSql, csParams) = case _statusQueryStationId variation of
        Just sid -> (" AND si.station_id = ?", [PG.toField sid])
        Nothing  -> ("", [])
      (whereClause, whereParams) = buildStatusVariationWhere "s" variation
      sql = fromString $
        "WITH charging_stations AS MATERIALIZED ( \
        \  SELECT " <> stationInformationCols "si" <> " \
        \  FROM station_information si \
        \  WHERE si.is_charging_station = true \
        \    AND si.active = true" <> csSidSql <> " \
        \), " <> chargingLaggedCteSql whereClause <> ", \
        \agg AS ( \
        \  SELECT info_station_id, " <> chargingAggColsSql <> " \
        \  FROM lagged \
        \  GROUP BY info_station_id \
        \) \
        \SELECT " <> stationInformationCols "cs" <> ", \
        \  agg.total_disabled, agg.c_efit, agg.c_efit_g5, agg.c_cosmo, agg.c_astro, agg.c_metro \
        \FROM agg \
        \JOIN charging_stations cs ON cs.station_id = agg.info_station_id"
  map unChargingEventsRow <$> withDbConnection (\conn ->
    PG.query conn sql (csParams <> whereParams))

-- | System-wide (or single-station) 1-row aggregate charging totals across active charging stations:
-- @(totalDisabledChange, dEFit, dEFitG5, dCosmo, dAstro, dMetro)@.
queryChargingEventsTotal :: Database :> es
                         => StatusVariationQuery
                         -> Eff es (Int32, Int32, Int32, Int32, Int32, Int32)
queryChargingEventsTotal variation = do
  let (csSidSql, csParams) = case _statusQueryStationId variation of
        Just sid -> (" AND si.station_id = ?", [PG.toField sid])
        Nothing  -> ("", [])
      (whereClause, whereParams) = buildStatusVariationWhere "s" variation
      sql = fromString $
        "WITH charging_stations AS MATERIALIZED ( \
        \  SELECT si.station_id \
        \  FROM station_information si \
        \  WHERE si.is_charging_station = true \
        \    AND si.active = true" <> csSidSql <> " \
        \), " <> chargingLaggedCteSql whereClause <> " \
        \SELECT " <> chargingAggColsSql <> " \
        \FROM lagged"
  rows <- withDbConnection $ \conn ->
    PG.query conn sql (csParams <> whereParams)
  pure $ fromMaybe (0, 0, 0, 0, 0, 0) (listToMaybe rows)
