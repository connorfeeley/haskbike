{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- |

module Haskbike.Server.API.Data
     ( statusHandler
     ) where

import           Data.Aeson                                          ( toEncoding )
import qualified Data.ByteString.Lazy                                as BL
import           Data.Csv                                            ( encodeDefaultOrderedByName )
import qualified Data.Text                                           as T
import           Data.Time
import           Data.Time.Extras

import           Effectful
import           Effectful.Concurrent.Async                          ( Concurrent, concurrently )
import           Effectful.Reader.Static                             ( Reader, ask, asks )

import           Haskbike.API.VehicleType
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Expressions                       ( queryStationBefore )
import           Haskbike.Database.Operations.Dockings
import           Haskbike.Database.Operations.Factors
import           Haskbike.Database.Operations.StationOccupancy
import           Haskbike.Database.StatusVariationQuery
import qualified Haskbike.Database.Tables.StationOccupancy           as DB
import           Haskbike.Effects.Database                           ( Database )
import           Haskbike.Effects.Log                                ( Log, logDebug, logInfo )
import           Haskbike.Server.Cache.ServerCaches                  ( ServerCaches (..) )
import           Haskbike.Server.Cache.TTL                           ( cacheControlForRange, lookupOrFill )
import           Haskbike.Server.Components.PerformanceData
import           Haskbike.Server.Data.EmptyFullData
import           Haskbike.Server.Data.FactorsCSV
import           Haskbike.Server.Data.FastJSON
import           Haskbike.Server.Data.StationList
import           Haskbike.Server.Data.StationStatusVisualization
import           Haskbike.Server.Data.SystemInformationVisualization
import           Haskbike.Server.Routes.Data
import           Haskbike.Server.StatusDataParams
import           Haskbike.ServerConfig                               ( ServerConfig )

import           Servant                                             hiding ( (:>) )
import           Servant.Server.Generic


-- * Handlers.

statusHandler :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Concurrent :> es, IOE :> es) => DataAPI (AsServerT (Eff es))
statusHandler =  DataAPI { dataForStation       = stationStatusData
                         , integralsForStation  = stationIntegralData
                         , factorsForStation    = stationFactorData
                         , systemInfoData       = systemInfoDataHandler
                         , performanceCsv       = performanceCsvHandler
                         , dockingEventsData    = handleDockingEventsData
                         , chargingEventsData   = handleChargingEventsData
                         , stationListData      = handleStationListData
                         , emptyFullData        = handleEmptyFullData
                         }


stationStatusData :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader TimeZone :> es, IOE :> es)
                  => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                  -> Eff es (Headers '[Header "Cache-Control" T.Text] [StationStatusVisualization])
stationStatusData stationId startTime endTime = do
  tz <- ask @TimeZone
  now <- liftIO getCurrentTime
  logInfo $ "Creating JSON payload for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) startTime <> ", end time: " <> (T.pack . show) endTime <> " "
  dataSource <- generateJsonDataSource stationId startTime endTime
  logDebug "Created JSON payload"
  pure $ addHeader (cacheControlForRange now (localTimeToUTC tz <$> endTime)) dataSource


stationIntegralData :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                    => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                    -> Eff es (Headers '[Header "Cache-Control" T.Text] [FastStatusIntegral])
stationIntegralData stationId startTime endTime = do
  tz <- ask @TimeZone
  now <- liftIO getCurrentTime
  logInfo $ "Creating integral JSON payload for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) startTime <> ", end time: " <> (T.pack . show) endTime <> " "
  dataSource <- generateJsonDataSourceIntegral stationId startTime endTime
  logDebug "Created integral JSON payload"
  pure $ addHeader (cacheControlForRange now (localTimeToUTC tz <$> endTime)) (map FastStatusIntegral dataSource)


stationFactorData :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                  => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                  -> Eff es (Headers '[Header "Cache-Control" T.Text] [FastStatusFactor])
stationFactorData stationId startTime endTime = do
  tz <- ask @TimeZone
  now <- liftIO getCurrentTime
  logInfo $ "Creating factor JSON payload for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) startTime <> ", end time: " <> (T.pack . show) endTime <> " "
  dataSource <- generateJsonDataSourceFactor stationId startTime endTime
  logDebug "Created factor JSON payload"
  pure $ addHeader (cacheControlForRange now (localTimeToUTC tz <$> endTime)) (map FastStatusFactor dataSource)

systemInfoDataHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                      => Maybe LocalTime -> Maybe LocalTime
                      -> Eff es (Headers '[Header "Cache-Control" T.Text] [SystemInformationCountVisualization])
systemInfoDataHandler startTime endTime = do
  tz <- ask @TimeZone
  now <- liftIO getCurrentTime
  logInfo $ "Creating system information JSON payload for {start time: " <> (T.pack . show) startTime <> ", end time: " <> (T.pack . show) endTime <> " "
  dataSource <- generateJsonDataSourceSysInfo startTime endTime
  logDebug "Created system information JSON payload"
  pure $ addHeader (cacheControlForRange now (localTimeToUTC tz <$> endTime)) dataSource

performanceCsvHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                      => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                      -> Eff es (Headers '[Header "Content-Disposition" T.Text, Header "Cache-Control" T.Text] BL.ByteString)
performanceCsvHandler stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  logInfo $ "Creating performance data CSV payload for {station ID: " <> (T.pack . show) stationId <> ", start time: " <> (T.pack . show) startTime <> ", end time: " <> (T.pack . show) endTime <> " "

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let range = enforceTimeRangeBounds params
  let endUtc = localTimeToUTC tz (latestTime range)
  let variation = StatusVariationQuery (fromIntegral <$> stationId)
        [ EarliestTime (localTimeToUTC tz (earliestTime range))
        , LatestTime   endUtc
        ]

  -- PerformanceDataCSV serializes only integrals and factors (never
  -- performanceEmptyFull), so querying station_occupancy here was pure waste
  -- (and crashed via partial 'head' when occupancy was empty).
  integrals <- queryIntegratedStatus variation

  logDebug "Created performance data CSV payload"

  let emptyFullUnused = DB.EmptyFull Nothing Nothing
      fileContent     = encodeIntegrals emptyFullUnused integrals

  let stationIdString :: String = maybe "system" show stationId
  let filename :: String = stationIdString <> "-performance-" <> show (earliestTime range) <> "-" <> show (latestTime range) <> ".csv"
  let dispHeader = "attachment; filename=\"" <> (T.pack . replaceSpaces) filename <> "\""
  let ccHeader   = cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)
  logDebug $ "Added file header: " <> dispHeader
  pure $ addHeader dispHeader (addHeader ccHeader (fileContent :: BL.ByteString))
  where
    encodeIntegrals emptyFullTup = encodeDefaultOrderedByName . map (PerformanceDataCSV . integralToPerformanceData emptyFullTup)

replaceSpaces :: String -> String
replaceSpaces [] = []
replaceSpaces (x:xs)
    | x == ' ' = "-" ++ replaceSpaces xs
    | otherwise = x : replaceSpaces xs

handleDockingEventsData :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                        => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                        -> Eff es (Headers '[Header "Cache-Control" T.Text] [FastDockingEventsCount])
handleDockingEventsData stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  -- TODO: awkward having to compute time bounds here and in 'StationStatusVisualization'
  let times' = enforceTimeRangeBounds (StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc))
  let (earliest, latest) = (earliestTime times', latestTime times')

  logInfo . T.pack $ "Rendering data for {station ID: " <> show stationId <> ", start time: " <> show earliest <> ", end time: " <> show latest <> "} "

  let variation = StatusVariationQuery (fromIntegral <$> stationId) [ EarliestTime (localTimeToUTC tz earliest)
                                                                    , LatestTime   (localTimeToUTC tz latest)
                                                                    ]
  events <- queryDockingEventsCount variation
  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)) (map FastDockingEventsCount events)

handleChargingEventsData :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                         => Maybe Int -> Maybe LocalTime -> Maybe LocalTime
                         -> Eff es (Headers '[Header "Cache-Control" T.Text] [FastChargingEvent])
handleChargingEventsData stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  -- TODO: awkward having to compute time bounds here and in 'StationStatusVisualization'
  let times' = enforceTimeRangeBounds (StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc))
  let (earliest, latest) = (earliestTime times', latestTime times')

  logInfo . T.pack $ "Rendering data for {station ID: " <> show stationId <> ", start time: " <> show earliest <> ", end time: " <> show latest <> "} "

  let variation = StatusVariationQuery (fromIntegral <$> stationId) [ EarliestTime (localTimeToUTC tz earliest)
                                                                    , LatestTime   (localTimeToUTC tz latest)
                                                                    ]
  events <- queryChargingEventsCount variation
  let result = concatMap (\(_info, _totalCount, efitCount, efitG5Count, cosmoCount, astroCount, metroCount) ->
                            [ FastChargingEvent (ChargingEvent EFit   (fromIntegral efitCount))
                            , FastChargingEvent (ChargingEvent EFitG5 (fromIntegral efitG5Count))
                            , FastChargingEvent (ChargingEvent Cosmo  (fromIntegral cosmoCount))
                            , FastChargingEvent (ChargingEvent Astro  (fromIntegral astroCount))
                            , FastChargingEvent (ChargingEvent Metro  (fromIntegral metroCount))
                            ])
                         events
  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> endTime)) result


handleStationListData :: (Database :> es, Log :> es, Reader ServerCaches :> es, Reader TimeZone :> es, IOE :> es)
                      => Maybe LocalTime
                      -> Eff es (Headers '[Header "Cache-Control" T.Text] PreEncodedJSON)
handleStationListData latestTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime
  logInfo $ "Rendering station list data for time [" <> tshow latestTime <> "]"
  encoded <- case latestTime of
    Nothing -> do
      cache <- asks scStationListNow
      lookupOrFill cache () $ do
        now <- liftIO getCurrentTime
        latest <- queryStationBefore now
        pure $ encodePreEncodedList (toEncoding . uncurry StationListRecord) latest
    Just lt -> do
      latest <- queryStationBefore (localTimeToUTC tz lt)
      pure $ encodePreEncodedList (toEncoding . uncurry StationListRecord) latest
  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> latestTime)) encoded
  where
    tshow = T.pack . show


handleEmptyFullData :: (Database :> es, Log :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Concurrent :> es, IOE :> es)
                    => Maybe LocalTime -> Maybe LocalTime
                    -> Eff es (Headers '[Header "Cache-Control" T.Text] PreEncodedJSON)
handleEmptyFullData start end = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  logInfo $ "Rendering station empty/full data for time [" <> tshow start <> " - " <> tshow end <> "]"

  let startUtc    = start' currentUtc tz
      endUtc      = end' currentUtc tz
      startBucket = floorUtcToBucket occupancyCacheBucket startUtc
      endBucket   = ceilingUtcToBucket occupancyCacheBucket endUtc

  cache <- asks scStationOccupancyNow
  encoded <- lookupOrFill cache (startBucket, endBucket) $ do
    (latest, emptyFull) <- concurrently
      (queryStationBefore endUtc)
      (queryStationOccupancyBucketed 0 0 (Nothing :: Maybe Int) startUtc endUtc)
    let combined = combineStations latest (resultToEmptyFull emptyFull)
    pure $ encodePreEncodedList (encodeEmptyFullRecord . uncurry3 DB.EmptyFullRecord) combined

  pure $ addHeader (cacheControlForRange currentUtc (localTimeToUTC tz <$> end)) encoded
  where
    resultToEmptyFull = map (\(i, occ) -> (i, DB.emptyFullFromSecs (DB._stnOccEmptySec occ) (DB._stnOccFullSec occ)))
    tshow = T.pack . show
    start' cUtc tz = maybe (addUTCTime (-60 * 60 * 24) cUtc) (localTimeToUTC tz) start
    end'   cUtc tz = maybe cUtc (localTimeToUTC tz) end

-- | Uncurry a function of three arguments.
uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (x, y, z) = f x y z
