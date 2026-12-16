{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- |

module Haskbike.Server.API.Components
     ( ComponentsAPI (..)
     , EventsComponentAPI (..)
     , componentsHandler
     ) where

import           Data.Int                                                ( Int32 )
import           Data.Maybe                                              ( listToMaybe )
import qualified Data.Text                                               as T
import           Data.Time
import           Data.Time.Extras

import           Effectful
import           Effectful.Concurrent.Async                              ( Concurrent, concurrently )
import           Effectful.Error.Static                                  ( Error, throwError )
import           Effectful.Reader.Static                                 ( Reader, ask, asks )

import           Haskbike.Database.EndpointQueried                       ( EndpointQueried )
import           Haskbike.Database.Expressions
import           Haskbike.Database.Operations.Dockings
import           Haskbike.Database.Operations.Factors
import           Haskbike.Database.Operations.StationOccupancy
import           Haskbike.Database.StatusVariationQuery                  ( StatusThreshold (..),
                                                                           StatusVariationQuery (..) )
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationOccupancy
import qualified Haskbike.Database.Tables.StationOccupancy               as DB
import           Haskbike.Effects.Database                               ( Database )
import           Haskbike.Effects.Log                                    ( Log, logDebug )
import           Haskbike.Server.Cache.ChargingInfra                     ( lookupOrFillChargingInfra )
import           Haskbike.Server.Cache.ServerCaches                      ( ServerCaches (..) )
import           Haskbike.Server.Cache.TTL                               ( cacheControlForRange, cacheControlLive,
                                                                           lookupOrFill )
import           Haskbike.Server.Components.ChargingHeader
import           Haskbike.Server.Components.ChargingInfrastructureHeader
import           Haskbike.Server.Components.DockingHeader
import           Haskbike.Server.Components.PerformanceData
import           Haskbike.Server.Components.QueryHistory
import           Haskbike.Server.LatestQueries
import           Haskbike.Server.Routes.Components
import           Haskbike.Server.StatusDataParams
import           Haskbike.ServerConfig                                   ( ServerConfig (..) )

import           Servant                                                 hiding ( throwError, (:>) )
import           Servant.Server.Generic                                  ( AsServerT )

componentsHandler :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Error ServerError :> es, Concurrent :> es, IOE :> es)
                  => ComponentsAPI (AsServerT (Eff es))
componentsHandler =
  ComponentsAPI { eventsComponents = eventsComponentHandler }

eventsComponentHandler :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Error ServerError :> es, Concurrent :> es, IOE :> es)
                       => EventsComponentAPI (AsServerT (Eff es))
eventsComponentHandler = EventsComponentAPI
  { dockingEventsHeader          = dockingsHeader
  , chargingEventsHeader         = chargingsHeader
  , chargingInfrastructureHeader = chargingInfrastructureHeaderHandler
  , performanceHeader            = performanceHeaderHandler
  , latestQueries                = latestQueriesHandler
  , queryHistory                 = queryHistoryHandler
  }

dockingsHeader :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
               => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
               -> Eff es (Headers '[Header "Cache-Control" T.Text] DockingHeader)
dockingsHeader stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  -- TODO: awkward having to compute time bounds here and in 'StationStatusVisualization'
  let times' = enforceTimeRangeBounds (StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc))
  let (earliest, latest) = (earliestTime times', latestTime times')

  logDebug $ "Rendering docking component for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) earliest <> ", end time: " <> (T.pack . show) latest

  let variation = StatusVariationQuery (fromIntegral <$> stationId) [ EarliestTime (localTimeToUTC tz earliest)
                                                                    , LatestTime   (localTimeToUTC tz latest)
                                                                    ]
  -- TODO(integrate-sql-fixer): when stationId == Nothing, switch to
  -- 'queryDockingEventsTotal variation' to skip the station_information join.
  events <- queryDockingEventsCount variation
  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)) (DockingHeader events)

chargingsHeader :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                -> Eff es (Headers '[Header "Cache-Control" T.Text] ChargingHeader)
chargingsHeader stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  -- TODO: awkward having to compute time bounds here and in 'StationStatusVisualization'
  let times' = enforceTimeRangeBounds (StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc))
  let (earliest, latest) = (earliestTime times', latestTime times')

  logDebug $ "Rendering charging component for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) earliest <> ", end time: " <> (T.pack . show) latest

  let variation = StatusVariationQuery (fromIntegral <$> stationId) [ EarliestTime (localTimeToUTC tz earliest)
                                                                    , LatestTime   (localTimeToUTC tz latest)
                                                                    ]
  -- TODO(integrate-sql-fixer): when stationId == Nothing, switch to
  -- 'queryChargingEventsTotal variation' to skip the station_information join.
  chargings <- queryChargingEventsCount variation

  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)) (ChargingHeader chargings)

chargingInfrastructureHeaderHandler :: (Database :> es, Reader ServerConfig :> es, Reader TimeZone :> es, Error ServerError :> es, IOE :> es)
                                    => Maybe LocalTime
                                    -> Eff es (Headers '[Header "Cache-Control" T.Text] ChargingInfrastructureHeader)
chargingInfrastructureHeaderHandler t = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  -- Query charging infrastructure at given time via the bounded single-flight
  -- TTL cache. Concurrent users hitting "now" coalesce on the same 5-minute
  -- bucketed key, and historical ?time= queries cannot evict the hot entry.
  ref <- asks serverChargingInfraCache
  infra <- lookupOrFillChargingInfra ref (maybe currentUtc (localTimeToUTC tz) t)

  case infra of
    Just (eStationCnt, eDockCnt) ->
      pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> t)) $
        ChargingInfrastructureHeader { chargingStationCount = fromIntegral eStationCnt
                                     , chargingDockCount    = fromIntegral eDockCnt
                                     }
    _ ->  throwError err500 { errBody = "Unable to calculate charging infrastructure counts." }

performanceHeaderHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, Error ServerError :> es, Concurrent :> es, IOE :> es)
                         => Int -> Maybe LocalTime -> Maybe LocalTime
                         -> Eff es (Headers '[Header "Cache-Control" T.Text] PerformanceData)
performanceHeaderHandler stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let range = enforceTimeRangeBounds params

  (statusIntegrals, emptyFullTups) <- concurrently
    (queryIntegratedStatus $
      StatusVariationQuery stationId'
        [ EarliestTime (localTimeToUTC tz (earliestTime range))
        , LatestTime   (localTimeToUTC tz (latestTime   range))
        ])
    (queryStationOccupancyBucketed 0 0 stationId' (localTimeToUTC tz (earliestTime range)) (localTimeToUTC tz (latestTime range)))

  perf <- mapPerformanceResult (listToMaybe statusIntegrals) (listToMaybe emptyFullTups)
  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)) perf
  where
    stationId' :: Maybe Int32
    stationId' = (Just . fromIntegral) stationId

-- | Calculate an 'EmptyFull' given a row from the result of 'queryStationOccupancy'.
calcEmptyFull :: (StationInformation, StationOccupancy) -> EmptyFull
calcEmptyFull (_, occ) = DB.emptyFullFromSecs (DB._stnOccEmptySec occ) (DB._stnOccFullSec occ)

-- | Construct a 'PerformanceData' into a 'PerformanceData', throwing a 'ServerError' if either are 'Nothing'.
mapPerformanceResult :: Error ServerError :> es
                     => Maybe StatusIntegral -> Maybe (StationInformation, StationOccupancy)
                     -> Eff es PerformanceData
mapPerformanceResult (Just integrals) (Just emptyFullTups) = pure $ integralToPerformanceData (calcEmptyFull emptyFullTups) integrals
mapPerformanceResult _                _                    = throwError err500 { errBody = "No occupancy data found." }


latestQueriesHandler :: (Database :> es, Reader ServerCaches :> es, Reader TimeZone :> es, IOE :> es)
                     => Maybe LocalTime
                     -> Eff es (Headers '[Header "Cache-Control" T.Text] LatestQueries)
latestQueriesHandler _t = do
  tz <- ask @TimeZone
  cache <- asks scLatestQueries
  res <- lookupOrFill cache () (latestQueryLogsToMap tz <$> queryLatestQueryLogs)
  pure $ addHeader cacheControlLive res

queryHistoryHandler :: Log :> es
                    => Maybe EndpointQueried
                    -> Maybe UTCTime
                    -> Maybe UTCTime
                    -> Eff es QueryHistoryComponent
queryHistoryHandler ep startTime endTime = do
  logDebug "Rendering query log history component"

  pure $ QueryHistoryComponent ep startTime endTime
