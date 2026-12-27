{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Query logs API definitions.

module Haskbike.Server.API.Debug.QueryLogs
     ( queryApiHandler
     ) where

import           Data.Aeson                                ( ToJSON (..), Value )
import qualified Data.Text                                 as T
import           Data.Time                                 ( LocalTime, TimeZone, UTCTime, addUTCTime, getCurrentTime,
                                                             localTimeToUTC )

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

queryApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es) => QueryLogsAPI (AsServerT (Eff es))
queryApiHandler = QueryLogsAPI
  { history = queryLogsHistoryApiHandler }


-- * QueryLogsHistoryAPI handlers

queryLogsHistoryApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es) => QueryLogsHistoryAPI (AsServerT (Eff es))
queryLogsHistoryApiHandler = QueryLogsHistoryAPI
  { allHistory         = queryAllHistoryHandler
  , historyForEndpoint = queryEndpointHistoryHandler
  }


-- | Generic handler for querying query history.
--
-- Defaults omitted @end-time@ to @now@ and omitted @start-time@ to 30 days
-- prior so unbounded requests stay fast and index-friendly.
queryHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                    => Maybe EndpointQueried -> Maybe LocalTime -> Maybe LocalTime
                    -> Eff es Value
queryHistoryHandler ep startTime endTime = do
  tz  <- ask @TimeZone
  now <- liftIO getCurrentTime
  let endUtc   = maybe now (localTimeToUTC tz) endTime
      startUtc = maybe (addUTCTime (-30 * 24 * 3600) endUtc) (localTimeToUTC tz) startTime
  logInfo $
    case ep of
      Nothing  -> "Querying all endpoint query history"
      Just ep' -> "Querying query history for endpoint " <> T.pack (show ep')

  queries       :: [QueryHistoryRecord UTCTime] <- fmap fromRecords <$> queryHistoryBetween ep (Just startUtc) (Just endUtc)
  let queriesLt :: [QueryHistoryRecord LocalTime] = toLocalTime tz <$> queries
  pure $ toJSON queriesLt


-- | Handler for querying all query history.
queryAllHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                       => Maybe LocalTime -> Maybe LocalTime
                       -> Eff es Value
queryAllHistoryHandler startTime endTime =
  queryHistoryHandler Nothing startTime endTime


-- | Handler for querying query history for a specific endpoint.
queryEndpointHistoryHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                            => EndpointQueried -> Maybe LocalTime -> Maybe LocalTime
                            -> Eff es Value
queryEndpointHistoryHandler ep startTime endTime =
  queryHistoryHandler (Just ep) startTime endTime
