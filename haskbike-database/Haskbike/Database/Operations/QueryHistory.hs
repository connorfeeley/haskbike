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
import           Data.Time                          ( UTCTime (..), fromGregorian )

import           Database.Beam                      hiding ( Database )
import           Database.Beam.Postgres
import qualified Database.Beam.Postgres             as Pg

import           Effectful

import           Haskbike.Database.BikeShare
import           Haskbike.Database.EndpointQueried  ( EndpointQueried )
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Database          ( Database, withPostgres )

import           Prelude                            hiding ( log )


type QueryHistorySummary =
  ( EndpointQueried
  , (Int32, Double, Maybe UTCTime)
  , (Int32, Double, Maybe UTCTime)
  , (Int32, Double, Maybe UTCTime)
  )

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
-- with an explicit @endpoint IN (...)@ predicate so PostgreSQL can use
-- @queries_endpoint_time_desc_idx@ when time bounds are supplied.
queryHistoryBetween :: Database :> es
                    => Maybe EndpointQueried
                    -> Maybe UTCTime
                    -> Maybe UTCTime
                    -> Eff es [QueryHistorySummary]
queryHistoryBetween mEp mStart mEnd =
  withPostgres $ runSelectReturningList $ select $ queryHistoryBetweenQ mEp mStart mEnd

-- | Expression to calculate query statistics for each endpoint (unbounded).
queryHistoryE :: ( exp ~ QGenExpr
                 , ctx ~ QValueContext
                 , be ~ Postgres
                 , db ~ BikeshareDb
                 , tup ~ (exp ctx be s Int32, exp ctx be s Double, exp ctx be s (Maybe UTCTime))
                 )
              => Maybe EndpointQueried -> With be db (Q be db s ( exp ctx be s EndpointQueried, tup, tup, tup))
queryHistoryE ep = queryHistoryBetweenE ep Nothing Nothing

-- | Single-pass Beam 'With' expression wrapping 'queryHistoryBetweenQ'.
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
queryHistoryBetweenE mEp mStart mEnd = pure $ queryHistoryBetweenQ mEp mStart mEnd

-- | Single-pass Beam query to calculate query statistics for each endpoint
-- with optional @[startTime, endTime]@ bounds, using the telescoping @MAX - MIN@
-- identity instead of 3× window @LAG()@ sorts.
queryHistoryBetweenQ :: ( exp ~ QGenExpr
                        , ctx ~ QValueContext
                        , be ~ Postgres
                        , db ~ BikeshareDb
                        , tup ~ (exp ctx be s Int32, exp ctx be s Double, exp ctx be s (Maybe UTCTime))
                        )
                     => Maybe EndpointQueried
                     -> Maybe UTCTime
                     -> Maybe UTCTime
                     -> Q be db s (exp ctx be s EndpointQueried, tup, tup, tup)
queryHistoryBetweenQ mEp mStart mEnd =
  aggregate_ (\row ->
    let t       = _queryLogTime row
        isOk    = _queryLogSuccess row ==. val_ True
        isFail  = _queryLogSuccess row ==. val_ False
        totCnt  = cast_ (as_ @Int32 countAll_) int
        okCnt   = cast_ (as_ @Int32 (countAll_ `filterWhere_` isOk)) int
        failCnt = cast_ (as_ @Int32 (countAll_ `filterWhere_` isFail)) int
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
  filter_ (\q ->
    let epCond = case mEp of
          Just ep -> _queryLogEndpoint q ==. val_ ep
          Nothing -> _queryLogEndpoint q `in_` map val_ [minBound .. maxBound]
        timeConds =
          maybe [] (\st -> [_queryLogTime q >=. val_ st]) mStart
          <> maybe [] (\en -> [_queryLogTime q <=. val_ en]) mEnd
    in foldl (&&.) epCond timeConds
  ) $
  all_ (bikeshareDb ^. bikeshareQueryLog)
  where
    epochFallback :: UTCTime
    epochFallback = UTCTime (fromGregorian 1970 1 1) 0
