{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- |

module Haskbike.Server.API.Visualization
     ( performanceCsvPageHandler
     , systemInfoVisualizationPage
     , visualizationHandler
     ) where

import           Control.Lens

import           Data.Default.Class                              ( def )
import           Data.Maybe                                      ( fromMaybe, listToMaybe )
import qualified Data.Text                                       as T
import           Data.Time
import           Data.Time.Extras

import           Effectful
import           Effectful.Error.Static                          ( Error, throwError )
import           Effectful.Reader.Static                         ( Reader, ask, asks )

import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Expressions                   ( infoByIdQ )
import           Haskbike.Database.Operations
import           Haskbike.Database.Tables.StationInformation
import qualified Haskbike.Database.Tables.StationOccupancy       as DB
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                       ( Database )
import           Haskbike.Effects.Log                            ( Log, logInfo )
import           Haskbike.Server.Cache.ServerCaches              ( ServerCaches (..) )
import           Haskbike.Server.Cache.TTL                       ( lookupOrFill )
import           Haskbike.Server.Page.List.StationList
import           Haskbike.Server.Page.PerformanceCSV
import           Haskbike.Server.Page.QueryHistory               ( QueryHistoryComponent (QueryHistoryComponent),
                                                                   QueryHistoryPage (..) )
import           Haskbike.Server.Page.SideMenu
import           Haskbike.Server.Page.StationMap
import           Haskbike.Server.Page.StationStatusVisualization
import           Haskbike.Server.Page.SystemInfoVisualization
import           Haskbike.Server.Page.SystemStatusVisualization
import           Haskbike.Server.Routes.Data
import           Haskbike.Server.Routes.Static
import           Haskbike.Server.Routes.Visualization
import           Haskbike.ServerConfig                           ( ServerConfig (..) )
import           Haskbike.TimeInterval

import           Servant                                         hiding ( throwError, (:>) )
import           Servant.Server.Generic


-- * Handlers.

visualizationHandler :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Error ServerError :> es, IOE :> es)
                     => VisualizationAPI (AsServerT (Eff es))
visualizationHandler = VisualizationAPI
  { visualization = visualizationRoutesHandler
  }

visualizationRoutesHandler :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Error ServerError :> es, IOE :> es)
                           => VisualizationRoutesAPI (AsServerT (Eff es))
visualizationRoutesHandler = VisualizationRoutesAPI
  { pageForStation       = stationStatusVisualizationPage
  , systemStatus         = systemStatusVisualizationPage
  , stationList          = stationListPageHandler
  , stationEmptyFullList = stationEmptyFullListPage
  , stationMap           = stationMapPageHandler
  , systemInfo           = systemInfoVisualizationPage
  , performanceCsvPage   = performanceCsvPageHandler
  , queryHistoryPage     = queryHistoryPageHandler
  }

-- | Create the station status visualization page record.
stationStatusVisualizationPage :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader TimeZone :> es, Error ServerError :> es, IOE :> es)
                               => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                               -> Eff es (PureSideMenu StationStatusVisualizationPage)
stationStatusVisualizationPage (Just stationId) startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  info <- infoByIdQ stationId

  case info of
    [info'] -> do
      logInfo $ "Matched station information: " <> _infoName info'
      assetsLocation <- asks serverAssets
      sideMenu $
        StationStatusVisualizationPage { _statusVisPageStationInfo    = info'
                                       , _statusVisPageStationId      = stationId
                                       , _statusVisPageTimeRange      = TimePair startTime endTime tz currentUtc
                                       , _statusVisPageTimeZone       = tz
                                       , _statusVisPageCurrentUtc     = currentUtc
                                       , _statusVisPageDataLink       = fieldLink dataForStation (Just stationId) startTime endTime
                                       , _statusVisPageMapLink        = stationMap (visualization visualizationRoutesLinks) (Just stationId) Nothing
                                       , _statusVisPageExternalAssets = assetsLocation
                                       }
    _noInfoFound ->  throwError err404 { errBody = "Unknown station ID." }
stationStatusVisualizationPage Nothing _ _ =
  throwError err404 { errBody = "Station ID parameter is required." }


-- | Create the system status visualization page record.
systemStatusVisualizationPage :: (Database :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, IOE :> es)
                              => Maybe LocalTime -> Maybe LocalTime
                              -> Eff es (PureSideMenu SystemStatusVisualizationPage)
systemStatusVisualizationPage startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let fetchSnapshot targetUtc = do
        let earliest  = hourBefore targetUtc
            increment = minsPerHourlyInterval 4 -- 15 minutes
        -- TODO(integrate-sql-fixer): when endTime == Nothing, switch to
        -- 'queryCurrentSystemStatusSnapshot' (single station_lookup query).
        systemStatus <- querySystemStatusAtRange earliest targetUtc increment
        pure $ (fromMaybe def . listToMaybe . reverse . map systemStatusInfo) systemStatus

  latestSnapshot <- case endTime of
    Nothing -> do
      cache <- asks scSystemStatusNow
      lookupOrFill cache () (liftIO getCurrentTime >>= fetchSnapshot)
    Just lt -> fetchSnapshot (localTimeToUTC tz lt)

  assetsLocation <- asks serverAssets
  sideMenu $
    SystemStatusVisualizationPage { _systemStatusVisPageTimeRange      = TimePair startTime endTime tz currentUtc
                                  , _systemStatusVisPageTimeZone       = tz
                                  , _systemStatusVisPageCurrentUtc     = currentUtc
                                  , _systemStatusVisPageInfo           = latestSnapshot
                                  , _systemStatusVisPageDataLink       = fieldLink dataForStation Nothing startTime endTime
                                  , _systemStatusVisPageStaticLink     = fieldLink staticApi
                                  , _systemStatusVisPageExternalAssets = assetsLocation
                                  }
  where
    systemStatusInfo st =
      let bikeTypes = st ^. _6 in
      SystemStatusVisualizationInfo
      { sysStatVisInfNumStations   = 0
      , sysStatVisInfNumBikesAvail = st ^. _2 & fromIntegral
      , sysStatVisInfNumBikesDisab = st ^. _3 & fromIntegral
      , sysStatVisInfNumDocksAvail = st ^. _4 & fromIntegral
      , sysStatVisInfNumDocksDisab = st ^. _5 & fromIntegral
      , sysStatVisInfNumBoost      = fromIntegral (_availableBoost  bikeTypes)
      , sysStatVisInfNumIconic     = fromIntegral (_availableIconic bikeTypes)
      , sysStatVisInfNumEfit       = fromIntegral (_availableEfit   bikeTypes)
      , sysStatVisInfNumEfitG5     = fromIntegral (_availableEfitG5 bikeTypes)
      , sysStatVisInfNumChloe      = fromIntegral (_availableChloe  bikeTypes)
      , sysStatVisInfNumCosmo      = fromIntegral (_availableCosmo  bikeTypes)
      , sysStatVisInfNumAstro      = fromIntegral (_availableAstro  bikeTypes)
      , sysStatVisInfNumMetro      = fromIntegral (_availableMetro  bikeTypes)
      }

-- | Display a list of stations.
stationListPageHandler :: (Log :> es, Reader ServerConfig :> es)
                       => Maybe LocalTime
                       -> Eff es (PureSideMenu (StationList [(StationInformation, StationStatus)]))
stationListPageHandler _end = do
  logInfo "Rendering station list"

  sideMenu $
    StationList
    { _stationList           = [] -- FIXME: remove; list is queried by GridJS
    , _stationTimeRange      = (Nothing, Nothing)
    , _stationListInputs     = []
    , _visualizationPageLink = fieldLink pageForStation
    }

-- | Display a list of stations with their empty/full status.
stationEmptyFullListPage :: (Log :> es, Reader ServerConfig :> es)
                         => Maybe LocalTime -> Maybe LocalTime
                         -> Eff es (PureSideMenu (StationList [(StationInformation, StationStatus, DB.EmptyFull)]))
stationEmptyFullListPage start end = do
  logInfo $ "Rendering station empty/full list for time [" <> tshow start <> " - " <> tshow end <> "]"

  sideMenu $
    StationList
    { _stationList           = [] -- FIXME: remove; list is queried by GridJS
    , _stationTimeRange      = (start, end)
    , _stationListInputs     = []
    , _visualizationPageLink = fieldLink pageForStation
    }
  where
    tshow = T.pack . show

-- | Display the interactive station map page.
stationMapPageHandler :: (Log :> es, Reader ServerConfig :> es)
                      => Maybe Int -> Maybe LocalTime
                      -> Eff es (PureSideMenu StationMapPage)
stationMapPageHandler selectedId endTime = do
  logInfo "Rendering station map"

  sideMenu $
    StationMapPage
    { _stationMapSelectedId     = selectedId
    , _stationMapEndTime        = endTime
    , _stationMapDataLink       = fieldLink stationListData endTime
    , _stationMapStatusBaseLink = pageForStation (visualization visualizationRoutesLinks) Nothing Nothing Nothing
    }

-- | Create the system information visualization page record.
--
-- Defaults omitted time bounds to a rolling 30-day window so the Vega data
-- fetch hits the indexed bounded @queryLatestSystemInfoBetweenE@ path instead
-- of triggering an unbounded all-time full-table scan.
systemInfoVisualizationPage :: (Reader ServerConfig :> es, Reader TimeZone :> es, IOE :> es)
                            => Maybe LocalTime -> Maybe LocalTime
                            -> Eff es (PureSideMenu SystemInfoVisualizationPage)
systemInfoVisualizationPage startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let boundedEnd   = fromMaybe (utcToLocalTime tz currentUtc) endTime
      boundedStart = fromMaybe (utcToLocalTime tz (addUTCTime (-30 * 24 * 3600) (localTimeToUTC tz boundedEnd))) startTime

  assetsLocation <- asks serverAssets
  sideMenu $
    SystemInfoVisualizationPage
    { _sysInfoVisPageTimeRange      = TimePair (Just boundedStart) (Just boundedEnd) tz currentUtc
    , _sysInfoVisPageTimeZone       = tz
    , _sysInfoVisPageCurrentUtc     = currentUtc
    , _sysInfoVisPageDataLink       = fieldLink systemInfoData (Just boundedStart) (Just boundedEnd)
    , _sysInfoVisPageStaticLink     = fieldLink staticApi
    , _sysInfoVisPageSysStatusLink  = fieldLink systemStatus Nothing Nothing
    , _sysInfoVisPageExternalAssets = assetsLocation
    }

performanceCsvPageHandler :: (Log :> es, Reader ServerConfig :> es, Reader TimeZone :> es, IOE :> es)
                          => Maybe LocalTime -> Maybe LocalTime
                          -> Eff es (PureSideMenu PerformanceCSV)
performanceCsvPageHandler startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  logInfo "Rendering performance CSV page"

  sideMenu $
    PerformanceCSV
    { performanceCsvPageTimeRange  = TimePair startTime endTime tz currentUtc
    , performanceCsvPageTimeZone   = tz
    , performanceCsvPageCurrentUtc = currentUtc
    , performanceCsvPageDataLink   = fieldLink performanceCsv Nothing startTime endTime
    , performanceCsvPageStaticLink = fieldLink staticApi
    }

queryHistoryPageHandler :: (Log :> es, Reader ServerConfig :> es, Reader TimeZone :> es)
                        => Maybe EndpointQueried
                        -> Maybe LocalTime -> Maybe LocalTime
                        -> Eff es (PureSideMenu QueryHistoryPage)
queryHistoryPageHandler ep startTime endTime = do
  logInfo "Rendering query history page"

  tz <- ask @TimeZone
  let startTime' = localTimeToUTC tz <$> startTime
  let endTime'   = localTimeToUTC tz <$> endTime


  sideMenu . QueryHistoryPage $ QueryHistoryComponent ep startTime' endTime'
