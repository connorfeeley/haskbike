{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Query logs API definitions.

module Haskbike.Server.API.Debug.QueryLogs
     ( queryApiHandler
     ) where

import           Data.Aeson                                ( ToJSON (..), Value )
import qualified Data.Text                                 as T
import           Data.Time                                 ( LocalTime, TimeZone, UTCTime )

import           Effectful
import           Effectful.Reader.Static                   ( Reader, ask )

import           Haskbike.Database.EndpointQueried         ( EndpointQueried )
import           Haskbike.Database.Operations.QueryHistory
import           Haskbike.Effects.Database                 ( Database )
import           Haskbike.Effects.Log                      ( Log, logInfo )
import           Haskbike.Server.Data.QueryHistory
import           Haskbike.Server.Routes.Debug.QueryLogs

import           Servant.Server.Generic                    ( AsServerT )


-- * QueryLogsAPI handlers

queryApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es) => QueryLogsAPI (AsServerT (Eff es))
queryApiHandler = QueryLogsAPI
  { history = queryLogsHistoryApiHandler }


-- * QueryLogsHistoryAPI handlers

queryLogsHistoryApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es) => QueryLogsHistoryAPI (AsServerT (Eff es))
queryLogsHistoryApiHandler = QueryLogsHistoryAPI
  { allHistory         = queryAllHistoryHandler
  , historyForEndpoint = queryEndpointHistoryHandler
  }


-- Generic handler for querying query history.
-- TODO(integrate-sql-fixer): switch 'queryHistory ep' to
-- 'queryHistoryBetween ep (localTimeToUTC tz <$> startTime) (localTimeToUTC tz <$> endTime)'
-- once sql-fixer's branch is merged.
queryHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es)
                    => Maybe EndpointQueried -> Maybe LocalTime -> Maybe LocalTime
                    -> Eff es Value
queryHistoryHandler ep _startTime _endTime = do
  tz <- ask @TimeZone  -- Fetch the TimeZone from the environment
  logInfo $
    case ep of
      Nothing  -> "Querying all endpoint query history"
      Just ep' -> "Querying query history for endpoint " <> T.pack (show ep')

  queries       :: [QueryHistoryRecord UTCTime] <- fmap fromRecords <$> queryHistory ep
  let queriesLt :: [QueryHistoryRecord LocalTime] = toLocalTime tz <$> queries
  pure $ toJSON queriesLt


-- | Handler for querying all query history.
queryAllHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es)
                       => Maybe LocalTime -> Maybe LocalTime
                       -> Eff es Value
queryAllHistoryHandler _startTime _endTime = do
  queryHistoryHandler Nothing _startTime _endTime


-- | Handler for querying query history for a specific endpoint.
queryEndpointHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es)
                            => EndpointQueried -> Maybe LocalTime -> Maybe LocalTime
                            -> Eff es Value
queryEndpointHistoryHandler ep _startTime _endTime = do
  queryHistoryHandler (Just ep) _startTime _endTime
