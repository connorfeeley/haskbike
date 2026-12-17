{-# LANGUAGE AllowAmbiguousTypes   #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

-- | Expressions to fetch the history of queries for each endpoint.

module Haskbike.Database.Operations.QueryHistory
     ( queryHistory
     , queryHistoryBetween
     , queryHistoryBetweenE
     , queryHistoryE
     ) where

import           Control.Lens                       hiding ( reuse, (<.) )

import           Data.Int                           ( Int32 )
import           Data.List                          ( intercalate )
import           Data.String                        ( fromString )
import           Data.Time                          ( UTCTime (..), fromGregorian )

import           Database.Beam                      hiding ( Database )
import           Database.Beam.Postgres
import qualified Database.Beam.Postgres             as Pg
import qualified Database.PostgreSQL.Simple         as PG
import qualified Database.PostgreSQL.Simple.FromRow as PG
import qualified Database.PostgreSQL.Simple.ToField as PG

import           Effectful

import           Haskbike.Database.BikeShare
import           Haskbike.Database.EndpointQueried  ( EndpointQueried )
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Database          ( Database, withDbConnection )

import           Prelude                            hiding ( log )


type QueryHistorySummary =
  ( EndpointQueried
  , (Int32, Double, Maybe UTCTime)
  , (Int32, Double, Maybe UTCTime)
  , (Int32, Double, Maybe UTCTime)
  )

newtype QueryHistoryRow = QueryHistoryRow { unQueryHistoryRow :: QueryHistorySummary }

instance PG.FromRow QueryHistoryRow where
  fromRow = do
    ep     <- PG.field
    totCnt <- PG.field
    totAvg <- PG.field
    totMax <- PG.field
    okCnt  <- PG.field
    okAvg  <- PG.field
    okMax  <- PG.field
    flCnt  <- PG.field
    flAvg  <- PG.field
    flMax  <- PG.field
    pure $ QueryHistoryRow (ep, (totCnt, totAvg, totMax), (okCnt, okAvg, okMax), (flCnt, flAvg, flMax))

-- | Query summary statistics (total, successful, failed) for one or all endpoints
-- over all recorded history, using single-pass telescoping @GROUP BY@.
queryHistory :: Database :> es
             => Maybe EndpointQueried
             -> Eff es [QueryHistorySummary]
queryHistory ep = queryHistoryBetween ep Nothing Nothing

-- | Time-bounded query summary statistics for one or all endpoints.
--
-- Uses the mathematical telescoping identity
-- @AVG(t_i - t_{i-1}) = EXTRACT(EPOCH FROM (MAX(time) - MIN(time))) / COUNT(*)@
-- in a single @GROUP BY endpoint@ pass (avoiding 3× 26M-row @LAG()@ window sorts),
-- with @endpoint = ANY(enum_range(NULL::endpoint_queried))@ so PostgreSQL can use
-- @queries_endpoint_time_desc_idx@ when time bounds are supplied.
queryHistoryBetween :: Database :> es
                    => Maybe EndpointQueried
                    -> Maybe UTCTime
                    -> Maybe UTCTime
                    -> Eff es [QueryHistorySummary]
queryHistoryBetween mEp mStart mEnd = do
  let (epClause, epParams) = case mEp of
        Just ep -> ("q.endpoint = ?::endpoint_queried", [PG.toField ep])
        Nothing -> ("q.endpoint = ANY(enum_range(NULL::endpoint_queried))", [])
      startClauses = maybe [] (\t -> [("q.\"time\" >= ?", PG.toField t)]) mStart
      endClauses   = maybe [] (\t -> [("q.\"time\" <= ?", PG.toField t)]) mEnd
      allClauses   = (epClause, Nothing) : map (\(c, p) -> (c, Just p)) (startClauses <> endClauses)
      whereSql     = intercalate " AND " (map fst allClauses)
      params       = epParams <> [ p | (_, Just p) <- allClauses ]
      sql = fromString $
        "SELECT \
        \  q.endpoint, \
        \  COUNT(*)::int4, \
        \  COALESCE(EXTRACT(EPOCH FROM (MAX(q.\"time\") - MIN(q.\"time\")))::float8 / NULLIF(COUNT(*), 0), 0.0), \
        \  MAX(q.\"time\"), \
        \  COUNT(*) FILTER (WHERE q.success)::int4, \
        \  COALESCE(EXTRACT(EPOCH FROM (MAX(q.\"time\") FILTER (WHERE q.success) - MIN(q.\"time\") FILTER (WHERE q.success)))::float8 / NULLIF(COUNT(*) FILTER (WHERE q.success), 0), 0.0), \
        \  MAX(q.\"time\") FILTER (WHERE q.success), \
        \  COUNT(*) FILTER (WHERE NOT q.success)::int4, \
        \  COALESCE(EXTRACT(EPOCH FROM (MAX(q.\"time\") FILTER (WHERE NOT q.success) - MIN(q.\"time\") FILTER (WHERE NOT q.success)))::float8 / NULLIF(COUNT(*) FILTER (WHERE NOT q.success), 0), 0.0), \
        \  MAX(q.\"time\") FILTER (WHERE NOT q.success) \
        \FROM queries q \
        \WHERE " <> whereSql <> " \
        \GROUP BY q.endpoint"
  map unQueryHistoryRow <$> withDbConnection (\conn -> PG.query conn sql params)

-- | Expression to calculate query statistics for each endpoint (unbounded).
queryHistoryE :: ( exp ~ QGenExpr
                 , ctx ~ QValueContext
                 , be ~ Postgres
                 , db ~ BikeshareDb
                 , tup ~ (exp ctx be s Int32, exp ctx be s Double, exp ctx be s (Maybe UTCTime))
                 )
              => Maybe EndpointQueried -> With be db (Q be db s ( exp ctx be s EndpointQueried, tup, tup, tup))
queryHistoryE ep = queryHistoryBetweenE ep Nothing Nothing

-- | Single-pass Beam expression to calculate query statistics for each endpoint
-- with optional @[startTime, endTime]@ bounds, using the telescoping @MAX - MIN@
-- identity instead of 3× window @LAG()@ sorts.
queryHistoryBetweenE :: ( exp ~ QGenExpr
                        , ctx ~ QValueContext
                        , be ~ Postgres
                        , db ~ BikeshareDb
                        , tup ~ (exp ctx be s Int32, exp ctx be s Double, exp ctx be s (Maybe UTCTime))
                        )
                     => Maybe EndpointQueried
                     -> Maybe UTCTime
                     -> Maybe UTCTime
                     -> With be db (Q be db s (exp ctx be s EndpointQueried, tup, tup, tup))
queryHistoryBetweenE mEp mStart mEnd = pure $
  aggregate_ (\row ->
    let t       = _queryLogTime row
        isOk    = _queryLogSuccess row ==. val_ True
        isFail  = _queryLogSuccess row ==. val_ False
        totCnt  = as_ @Int32 countAll_
        okCnt   = as_ @Int32 (countAll_ `filterWhere_` isOk)
        failCnt = as_ @Int32 (countAll_ `filterWhere_` isFail)
        totMax  = max_ t
        totMin  = min_ t
        okMax   = max_ t `filterWhere_` isOk
        okMin   = min_ t `filterWhere_` isOk
        failMax = max_ t `filterWhere_` isFail
        failMin = min_ t `filterWhere_` isFail
        avgDelta cnt mx mn =
          ifThenElse_ (cnt ==. val_ 0) (val_ 0.0)
            (cast_ (extract_ Pg.epoch_ (fromMaybe_ (val_ epochFallback) mx)
                  - extract_ Pg.epoch_ (fromMaybe_ (val_ epochFallback) mn)) double
             / cast_ cnt double)
    in ( group_ (_queryLogEndpoint row)
       , (totCnt,  avgDelta totCnt  totMax  totMin,  totMax)
       , (okCnt,   avgDelta okCnt   okMax   okMin,   okMax)
       , (failCnt, avgDelta failCnt failMax failMin, failMax)
       )
  ) $
  filter_' (\q ->
    maybe (sqlBool_ (val_ True)) (\ep -> _queryLogEndpoint q ==?. val_ ep) mEp
    &&?. maybe (sqlBool_ (val_ True)) (\st -> sqlBool_ (_queryLogTime q >=. val_ st)) mStart
    &&?. maybe (sqlBool_ (val_ True)) (\en -> sqlBool_ (_queryLogTime q <=. val_ en)) mEnd
  ) $
  all_ (bikeshareDb ^. bikeshareQueryLog)
  where
    epochFallback :: UTCTime
    epochFallback = UTCTime (fromGregorian 1970 1 1) 0
