-- | Types and functions used to calculate availability factors.

module Haskbike.Database.Operations.Factors
     ( StatusFactor (..)
     , StatusIntegral (..)
     , integralToFactor
     , queryIntegratedStatus
     , queryStatusFactors
     , sumBikeStatusFactors
     , sumStatusFactors
     ) where

import           Data.Aeson
import           Data.Int                               ( Int32, Int64 )
import           Data.String                            ( fromString )

import           Database.Beam                          hiding ( Database, div_ )
import qualified Database.PostgreSQL.Simple             as PG
import qualified Database.PostgreSQL.Simple.FromRow     as PG

import           Effectful

import           Haskbike.Database.Operations.Utils     ( buildStatusVariationWhere )
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Effects.Database              ( Database, withDbConnection )


-- * Types and functions used to calculate availability integrals.

data StatusIntegral where
  StatusIntegral :: { intStatusStationId       :: Integer
                    , intStatusVariation       :: StatusVariationQuery

                    , intStatusCharging        :: Bool
                    , intStatusCapacity        :: Integer
                    , intStatusTotalSeconds    :: Integer

                    , intStatusSecBikesAvailable  :: Integer
                    , intStatusSecBikesDisabled   :: Integer
                    , intStatusSecDocksAvailable  :: Integer
                    , intStatusSecDocksDisabled   :: Integer

                    , intStatusSecBoostAvailable  :: Integer
                    , intStatusSecIconicAvailable :: Integer
                    , intStatusSecEfitAvailable   :: Integer
                    , intStatusSecEfitG5Available :: Integer
                    , intStatusSecChloeAvailable  :: Integer
                    , intStatusSecCosmoAvailable  :: Integer
                    , intStatusSecAstroAvailable          :: Integer
                    , intStatusSecMetroAvailable          :: Integer
                    , intStatusSecMetroBaseAvailable      :: Integer
                    , intStatusSecMetroConnectedAvailable :: Integer
                    , intStatusSecTrailerAvailable        :: Integer
                    } -> StatusIntegral
  deriving (Generic, Show, Eq)

instance ToJSON StatusIntegral where
  toJSON integral =
    object [ "station_id"                .= intStatusStationId     integral

           , "charging"                  .= intStatusCharging      integral
           , "capacity"                  .= intStatusCapacity      integral
           , "total_seconds"             .= intStatusTotalSeconds  integral

           , "bikes_available_seconds"   .= intStatusSecBikesAvailable  integral
           , "bikes_disabled_seconds"    .= intStatusSecBikesDisabled   integral
           , "docks_available_seconds"   .= intStatusSecDocksAvailable  integral
           , "docks_disabled_seconds"    .= intStatusSecDocksDisabled   integral

           , "boost_available_seconds"           .= intStatusSecBoostAvailable          integral
           , "iconic_available_seconds"          .= intStatusSecIconicAvailable         integral
           , "efit_available_seconds"            .= intStatusSecEfitAvailable           integral
           , "efit_g5_available_seconds"         .= intStatusSecEfitG5Available         integral
           , "chloe_available_seconds"           .= intStatusSecChloeAvailable          integral
           , "cosmo_available_seconds"           .= intStatusSecCosmoAvailable          integral
           , "astro_available_seconds"           .= intStatusSecAstroAvailable          integral
           , "metro_available_seconds"           .= intStatusSecMetroAvailable          integral
           , "metro_base_available_seconds"      .= intStatusSecMetroBaseAvailable      integral
           , "metro_connected_available_seconds" .= intStatusSecMetroConnectedAvailable integral
           , "trailer_available_seconds"         .= intStatusSecTrailerAvailable        integral
           ]

-- | Internal row decoder for 'queryIntegratedStatus'.
newtype IntegratedStatusRow = IntegratedStatusRow
  { unIntegratedStatusRow :: (StatusVariationQuery -> StatusIntegral) }

instance PG.FromRow IntegratedStatusRow where
  fromRow = do
    sId :: Int32    <- PG.field
    chg :: Bool     <- PG.field
    cap :: Int32    <- PG.field
    tot :: Int64    <- PG.field
    ba  :: Int64    <- PG.field
    bd  :: Int64    <- PG.field
    da  :: Int64    <- PG.field
    dd  :: Int64    <- PG.field
    b   :: Int64    <- PG.field
    i   :: Int64    <- PG.field
    e   :: Int64    <- PG.field
    eg  :: Int64    <- PG.field
    ch  :: Int64    <- PG.field
    co  :: Int64    <- PG.field
    a   :: Int64    <- PG.field
    m   :: Int64    <- PG.field
    mb  :: Int64    <- PG.field
    mc  :: Int64    <- PG.field
    tr  :: Int64    <- PG.field
    pure $ IntegratedStatusRow $ \variation ->
      StatusIntegral { intStatusVariation                    = variation
                     , intStatusStationId                    = fromIntegral sId
                     , intStatusCharging                     = chg
                     , intStatusCapacity                     = fromIntegral cap
                     , intStatusTotalSeconds                 = fromIntegral tot
                     , intStatusSecBikesAvailable            = fromIntegral ba
                     , intStatusSecBikesDisabled             = fromIntegral bd
                     , intStatusSecDocksAvailable            = fromIntegral da
                     , intStatusSecDocksDisabled             = fromIntegral dd
                     , intStatusSecBoostAvailable            = fromIntegral b
                     , intStatusSecIconicAvailable           = fromIntegral i
                     , intStatusSecEfitAvailable             = fromIntegral e
                     , intStatusSecEfitG5Available           = fromIntegral eg
                     , intStatusSecChloeAvailable            = fromIntegral ch
                     , intStatusSecCosmoAvailable            = fromIntegral co
                     , intStatusSecAstroAvailable            = fromIntegral a
                     , intStatusSecMetroAvailable            = fromIntegral m
                     , intStatusSecMetroBaseAvailable        = fromIntegral mb
                     , intStatusSecMetroConnectedAvailable   = fromIntegral mc
                     , intStatusSecTrailerAvailable          = fromIntegral tr
                     }

-- | Query time-weighted availability integrals per station using a single-pass CTE
-- that computes @dt@ once per row and joins active @station_information@ rows via
-- the partial @WHERE active = true@ index.
queryIntegratedStatus :: Database :> es => StatusVariationQuery -> Eff es [StatusIntegral]
queryIntegratedStatus variation = do
  let (whereClause, whereParams) = buildStatusVariationWhere "s" variation
      sql = fromString $
        "WITH lagged AS ( \
        \  SELECT \
        \    s.info_station_id, \
        \    CAST(EXTRACT(EPOCH FROM (s.last_reported - LAG(s.last_reported, 1, s.last_reported) OVER w)) AS int4) AS dt, \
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
        \    s.vehicle_types_available_metro, \
        \    s.vehicle_types_available_metro_base, \
        \    s.vehicle_types_available_metro_connected, \
        \    s.vehicle_types_available_trailer \
        \  FROM station_status s \
        \  WHERE " <> whereClause <> " \
        \  WINDOW w AS (PARTITION BY s.info_station_id ORDER BY s.last_reported ASC, s.info_reported ASC) \
        \), \
        \agg AS ( \
        \  SELECT \
        \    info_station_id, \
        \    COALESCE(SUM(dt), 0)::int8 AS total_seconds, \
        \    COALESCE(SUM(num_bikes_available::int8 * dt), 0)::int8 AS sec_ba, \
        \    COALESCE(SUM(num_bikes_disabled::int8  * dt), 0)::int8 AS sec_bd, \
        \    COALESCE(SUM(num_docks_available::int8 * dt), 0)::int8 AS sec_da, \
        \    COALESCE(SUM(num_docks_disabled::int8  * dt), 0)::int8 AS sec_dd, \
        \    COALESCE(SUM(vehicle_types_available_boost::int8           * dt), 0)::int8 AS sec_b, \
        \    COALESCE(SUM(vehicle_types_available_iconic::int8          * dt), 0)::int8 AS sec_i, \
        \    COALESCE(SUM(vehicle_types_available_efit::int8            * dt), 0)::int8 AS sec_e, \
        \    COALESCE(SUM(vehicle_types_available_efit_g5::int8         * dt), 0)::int8 AS sec_eg, \
        \    COALESCE(SUM(vehicle_types_available_chloe::int8           * dt), 0)::int8 AS sec_ch, \
        \    COALESCE(SUM(vehicle_types_available_cosmo::int8           * dt), 0)::int8 AS sec_co, \
        \    COALESCE(SUM(vehicle_types_available_astro::int8           * dt), 0)::int8 AS sec_a, \
        \    COALESCE(SUM(vehicle_types_available_metro::int8           * dt), 0)::int8 AS sec_m, \
        \    COALESCE(SUM(vehicle_types_available_metro_base::int8      * dt), 0)::int8 AS sec_mb, \
        \    COALESCE(SUM(vehicle_types_available_metro_connected::int8 * dt), 0)::int8 AS sec_mc, \
        \    COALESCE(SUM(vehicle_types_available_trailer::int8         * dt), 0)::int8 AS sec_tr \
        \  FROM lagged \
        \  GROUP BY info_station_id \
        \) \
        \SELECT \
        \  agg.info_station_id, \
        \  si.is_charging_station, \
        \  si.capacity, \
        \  agg.total_seconds, \
        \  agg.sec_ba, agg.sec_bd, agg.sec_da, agg.sec_dd, \
        \  agg.sec_b, agg.sec_i, agg.sec_e, agg.sec_eg, \
        \  agg.sec_ch, agg.sec_co, agg.sec_a, agg.sec_m, \
        \  agg.sec_mb, agg.sec_mc, agg.sec_tr \
        \FROM agg \
        \JOIN station_information si \
        \  ON si.station_id = agg.info_station_id \
        \ AND si.active = true"
  rows <- withDbConnection $ \conn ->
    PG.query conn sql whereParams
  pure $ map (($ variation) . unIntegratedStatusRow) rows


-- * Types and functions used to calculate availability factors.

data StatusFactor where
  StatusFactor :: { statusFactorStationId                 :: Integer
                  , statusFactorVariation                 :: StatusVariationQuery

                  , statusFactorCharging                  :: Bool
                  , statusFactorCapacity                  :: Integer
                  , statusFactorTotalSeconds              :: Integer

                  , statusFactorBikesAvailable            :: Double
                  , statusFactorBikesDisabled             :: Double
                  , statusFactorDocksAvailable            :: Double
                  , statusFactorDocksDisabled             :: Double

                  , statusFactorBoostAvailable            :: Double
                  , statusFactorIconicAvailable           :: Double
                  , statusFactorEfitAvailable             :: Double
                  , statusFactorEfitG5Available           :: Double
                  , statusFactorChloeAvailable            :: Double
                  , statusFactorCosmoAvailable            :: Double
                  , statusFactorAstroAvailable                   :: Double
                  , statusFactorMetroAvailable                   :: Double
                  , statusFactorMetroBaseAvailable               :: Double
                  , statusFactorMetroConnectedAvailable          :: Double
                  , statusFactorTrailerAvailable                 :: Double

                  , statusFactorNormalizedBoostAvailable         :: Double
                  , statusFactorNormalizedIconicAvailable        :: Double
                  , statusFactorNormalizedEfitAvailable          :: Double
                  , statusFactorNormalizedEfitG5Available        :: Double
                  , statusFactorNormalizedChloeAvailable         :: Double
                  , statusFactorNormalizedCosmoAvailable         :: Double
                  , statusFactorNormalizedAstroAvailable         :: Double
                  , statusFactorNormalizedMetroAvailable         :: Double
                  , statusFactorNormalizedMetroBaseAvailable     :: Double
                  , statusFactorNormalizedMetroConnectedAvailable :: Double
                  } -> StatusFactor
  deriving (Generic, Show, Eq)

instance ToJSON StatusFactor where
  toJSON factor =
    object [ "station_id"               .= statusFactorStationId    factor
           , "charging"                 .= statusFactorCharging     factor
           , "capacity"                 .= statusFactorCapacity     factor
           , "total_seconds"            .= statusFactorTotalSeconds factor

           , "bikes_available_factor"   .= statusFactorBikesAvailable  factor
           , "bikes_disabled_factor"    .= statusFactorBikesDisabled   factor
           , "docks_available_factor"   .= statusFactorDocksAvailable  factor
           , "docks_disabled_factor"    .= statusFactorDocksDisabled   factor

           , "boost_available_factor"           .= statusFactorBoostAvailable          factor
           , "iconic_available_factor"          .= statusFactorIconicAvailable         factor
           , "efit_available_factor"            .= statusFactorEfitAvailable           factor
           , "efit_g5_available_factor"         .= statusFactorEfitG5Available         factor
           , "chloe_available_factor"           .= statusFactorChloeAvailable          factor
           , "cosmo_available_factor"           .= statusFactorCosmoAvailable          factor
           , "astro_available_factor"           .= statusFactorAstroAvailable          factor
           , "metro_available_factor"           .= statusFactorMetroAvailable          factor
           , "metro_base_available_factor"      .= statusFactorMetroBaseAvailable      factor
           , "metro_connected_available_factor" .= statusFactorMetroConnectedAvailable factor
           , "trailer_available_factor"         .= statusFactorTrailerAvailable        factor

           , "boost_available_factor_normalized"           .= statusFactorNormalizedBoostAvailable          factor
           , "iconic_available_factor_normalized"          .= statusFactorNormalizedIconicAvailable         factor
           , "efit_available_factor_normalized"            .= statusFactorNormalizedEfitAvailable           factor
           , "efit_g5_available_factor_normalized"         .= statusFactorNormalizedEfitG5Available         factor
           , "chloe_available_factor_normalized"           .= statusFactorNormalizedChloeAvailable          factor
           , "cosmo_available_factor_normalized"           .= statusFactorNormalizedCosmoAvailable          factor
           , "astro_available_factor_normalized"           .= statusFactorNormalizedAstroAvailable          factor
           , "metro_available_factor_normalized"           .= statusFactorNormalizedMetroAvailable          factor
           , "metro_base_available_factor_normalized"      .= statusFactorNormalizedMetroBaseAvailable      factor
           , "metro_connected_available_factor_normalized" .= statusFactorNormalizedMetroConnectedAvailable factor
           ]

integralToFactor :: StatusIntegral -> StatusFactor
integralToFactor integral =
  StatusFactor { statusFactorVariation       = intStatusVariation    integral
               , statusFactorStationId       = intStatusStationId    integral
               , statusFactorCharging        = intStatusCharging     integral
               , statusFactorCapacity        = intStatusCapacity     integral
               , statusFactorTotalSeconds    = intStatusTotalSeconds integral
               , statusFactorBikesAvailable  = factor intStatusSecBikesAvailable
               , statusFactorBikesDisabled   = factor intStatusSecBikesDisabled
               , statusFactorDocksAvailable  = factor intStatusSecDocksAvailable
               , statusFactorDocksDisabled   = factor intStatusSecDocksDisabled

               , statusFactorBoostAvailable          = factor intStatusSecBoostAvailable
               , statusFactorIconicAvailable         = factor intStatusSecIconicAvailable
               , statusFactorEfitAvailable           = factor intStatusSecEfitAvailable
               , statusFactorEfitG5Available         = factor intStatusSecEfitG5Available
               , statusFactorChloeAvailable          = factor intStatusSecChloeAvailable
               , statusFactorCosmoAvailable          = factor intStatusSecCosmoAvailable
               , statusFactorAstroAvailable          = factor intStatusSecAstroAvailable
               , statusFactorMetroAvailable          = factor intStatusSecMetroAvailable
               , statusFactorMetroBaseAvailable      = factor intStatusSecMetroBaseAvailable
               , statusFactorMetroConnectedAvailable = factor intStatusSecMetroConnectedAvailable
               , statusFactorTrailerAvailable        = factor intStatusSecTrailerAvailable

               , statusFactorNormalizedBoostAvailable          = normalize intStatusSecBoostAvailable
               , statusFactorNormalizedIconicAvailable         = normalize intStatusSecIconicAvailable
               , statusFactorNormalizedEfitAvailable           = normalize intStatusSecEfitAvailable
               , statusFactorNormalizedEfitG5Available         = normalize intStatusSecEfitG5Available
               , statusFactorNormalizedChloeAvailable          = normalize intStatusSecChloeAvailable
               , statusFactorNormalizedCosmoAvailable          = normalize intStatusSecCosmoAvailable
               , statusFactorNormalizedAstroAvailable          = normalize intStatusSecAstroAvailable
               , statusFactorNormalizedMetroAvailable          = normalize intStatusSecMetroAvailable
               , statusFactorNormalizedMetroBaseAvailable      = normalize intStatusSecMetroBaseAvailable
               , statusFactorNormalizedMetroConnectedAvailable = normalize intStatusSecMetroConnectedAvailable
               }
  where
    totalSeconds = fromInteger (intStatusTotalSeconds integral)
    capacity     = fromInteger (intStatusCapacity     integral)
    factor field = boundFloat (fromInteger (field   integral) / totalSeconds / capacity)
    normalize field
      | availableFactorSum == 0 = 0
      | otherwise               = factor field / availableFactorSum
    availableFactorSum = factor intStatusSecBoostAvailable
                       + factor intStatusSecIconicAvailable
                       + factor intStatusSecEfitAvailable
                       + factor intStatusSecEfitG5Available
                       + factor intStatusSecChloeAvailable
                       + factor intStatusSecCosmoAvailable
                       + factor intStatusSecAstroAvailable
                       + factor intStatusSecMetroAvailable
                       + factor intStatusSecMetroBaseAvailable
                       + factor intStatusSecMetroConnectedAvailable

boundFloat :: RealFloat a => a -> a
boundFloat x
  | isInfinite x = 1.0
  | isNaN x = 0.0
  | otherwise = x

queryStatusFactors :: Database :> es => StatusVariationQuery -> Eff es [StatusFactor]
queryStatusFactors variation = map integralToFactor <$> queryIntegratedStatus variation

sumStatusFactors :: StatusFactor -> Double
sumStatusFactors factors = statusFactorBikesAvailable  factors
                         + statusFactorBikesDisabled   factors
                         + statusFactorDocksAvailable  factors
                         + statusFactorDocksDisabled   factors

sumBikeStatusFactors :: StatusFactor -> Double
sumBikeStatusFactors factors = statusFactorNormalizedBoostAvailable          factors
                             + statusFactorNormalizedIconicAvailable         factors
                             + statusFactorNormalizedEfitAvailable           factors
                             + statusFactorNormalizedEfitG5Available         factors
                             + statusFactorNormalizedChloeAvailable          factors
                             + statusFactorNormalizedCosmoAvailable          factors
                             + statusFactorNormalizedAstroAvailable          factors
                             + statusFactorNormalizedMetroAvailable          factors
                             + statusFactorNormalizedMetroBaseAvailable      factors
                             + statusFactorNormalizedMetroConnectedAvailable factors

