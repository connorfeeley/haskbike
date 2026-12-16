-- | This module contains types used to serialize station status data for use in the visualization API.

module Haskbike.Server.Data.StationStatusVisualization
     ( StationStatusVisualization (..)
     , dedupStationStatusVis
     , fromBeamStationStatusToVisJSON
     , fromVisRowToVisJSON
     , generateJsonDataSource
     , generateJsonDataSourceFactor
     , generateJsonDataSourceIntegral
     ) where

import           Control.Lens                                hiding ( (.=) )

import           Data.Aeson
import qualified Data.Aeson.Encoding                         as E
import qualified Data.Text                                   as T
import           Data.Time
import           Data.Time.Extras

import           Effectful
import           Effectful.Reader.Static                     ( Reader, ask, asks )

import           GHC.Generics                                ( Generic )

import           Haskbike.Database.Expressions
import           Haskbike.Database.Operations.Factors
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.StationInformation ( PrimaryKey (..) )
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                   ( Database )
import           Haskbike.Effects.Log                        ( Log, logDebug )
import           Haskbike.Server.StatusDataParams
import           Haskbike.ServerConfig                       ( ServerConfig (..) )
import           Haskbike.TimeInterval

import           TextShow                                    ( showt )


-- | Type representing a the visualization data for a BikeShare station's status.
data StationStatusVisualization where
  StationStatusVisualization :: { _statusVisStationId       :: !(Maybe Int)
                                , _statusVisLastReported    :: !UTCTime
                                , _statusVisChargingStation :: !Bool
                                , _statusVisBikesAvailable  :: !Int
                                , _statusVisBikesDisabled   :: !Int
                                , _statusVisDocksAvailable  :: !Int
                                , _statusVisDocksDisabled   :: !Int
                                , _statusVisAvailableBoost  :: !Int
                                , _statusVisAvailableIconic :: !Int
                                , _statusVisAvailableEfit   :: !Int
                                , _statusVisAvailableEfitG5 :: !Int
                                , _statusVisAvailableChloe  :: !Int
                                , _statusVisAvailableCosmo  :: !Int
                                , _statusVisAvailableAstro  :: !Int
                                , _statusVisAvailableMetro  :: !Int
                                } -> StationStatusVisualization
  deriving (Show, Generic, Eq, Ord)

instance ToJSON StationStatusVisualization where
  toJSON station =
    object [ "Station ID"           .= _statusVisStationId        station
           , "Last Reported"        .= _statusVisLastReported     station
           , "Charging"             .= _statusVisChargingStation  station
           , "Available Bikes "     .= _statusVisBikesAvailable   station
           , "Disabled Bikes"       .= _statusVisBikesDisabled    station
           , "Available Docks"      .= _statusVisDocksAvailable   station
           , "Disabled Docks"       .= _statusVisDocksDisabled    station
           , "Available Boost"      .= _statusVisAvailableBoost   station
           , "Available Mechanical" .= _statusVisAvailableIconic  station
           , "Available E-Fit"      .= _statusVisAvailableEfit    station
           , "Available E-Fit G5"   .= _statusVisAvailableEfitG5  station
           , "Available CHLOE"      .= _statusVisAvailableChloe   station
           , "Available Cosmo"      .= _statusVisAvailableCosmo   station
           , "Available Astro"      .= _statusVisAvailableAstro   station
           , "Available Metro"      .= _statusVisAvailableMetro   station
           ]

  toEncoding station =
    pairs ( "Station ID"            .= _statusVisStationId        station
         <> "Last Reported"         .= _statusVisLastReported     station
         <> E.pair "Charging"             (E.bool (_statusVisChargingStation  station))
         <> E.pair "Available Bikes "     (E.int  (_statusVisBikesAvailable   station))
         <> E.pair "Disabled Bikes"       (E.int  (_statusVisBikesDisabled    station))
         <> E.pair "Available Docks"      (E.int  (_statusVisDocksAvailable   station))
         <> E.pair "Disabled Docks"       (E.int  (_statusVisDocksDisabled    station))
         <> E.pair "Available Boost"      (E.int  (_statusVisAvailableBoost   station))
         <> E.pair "Available Mechanical" (E.int  (_statusVisAvailableIconic  station))
         <> E.pair "Available E-Fit"      (E.int  (_statusVisAvailableEfit    station))
         <> E.pair "Available E-Fit G5"   (E.int  (_statusVisAvailableEfitG5  station))
         <> E.pair "Available CHLOE"      (E.int  (_statusVisAvailableChloe   station))
         <> E.pair "Available Cosmo"      (E.int  (_statusVisAvailableCosmo   station))
         <> E.pair "Available Astro"      (E.int  (_statusVisAvailableAstro   station))
         <> E.pair "Available Metro"      (E.int  (_statusVisAvailableMetro   station))
          )

-- | Deduplicate consecutive unchanged states in a chronologically ordered
-- single-station time series while preserving:
--
--   * the first observation (exact range start state),
--   * every observation where any plotted count or flag changes, and
--   * the final observation (so Vega's @step-after@ area mark extends flat to
--     the exact last reported timestamp).
--
-- Mathematically lossless for @MInterpolate StepAfter@ charts: the step
-- function value at every timestamp in @[t_first, t_last]@ is identical.
dedupStationStatusVis :: [StationStatusVisualization] -> [StationStatusVisualization]
dedupStationStatusVis []       = []
dedupStationStatusVis [x]      = [x]
dedupStationStatusVis (x : xs) = x : go x xs
  where
    go _    []           = []
    go _    [lastEl]     = [lastEl]
    go prev (cur : rest)
      | sameVisualState prev cur = go prev rest
      | otherwise                = cur : go cur rest

    sameVisualState a b =
         _statusVisStationId       a == _statusVisStationId       b
      && _statusVisChargingStation a == _statusVisChargingStation b
      && _statusVisBikesAvailable  a == _statusVisBikesAvailable  b
      && _statusVisBikesDisabled   a == _statusVisBikesDisabled   b
      && _statusVisDocksAvailable  a == _statusVisDocksAvailable  b
      && _statusVisDocksDisabled   a == _statusVisDocksDisabled   b
      && _statusVisAvailableBoost  a == _statusVisAvailableBoost  b
      && _statusVisAvailableIconic a == _statusVisAvailableIconic b
      && _statusVisAvailableEfit   a == _statusVisAvailableEfit   b
      && _statusVisAvailableEfitG5 a == _statusVisAvailableEfitG5 b
      && _statusVisAvailableChloe  a == _statusVisAvailableChloe  b
      && _statusVisAvailableCosmo  a == _statusVisAvailableCosmo  b
      && _statusVisAvailableAstro  a == _statusVisAvailableAstro  b
      && _statusVisAvailableMetro  a == _statusVisAvailableMetro  b

-- | Convert from the Beam StationStatus type to StationStatusVisualization
fromBeamStationStatusToVisJSON :: StationStatus -> StationStatusVisualization
fromBeamStationStatusToVisJSON status =
  StationStatusVisualization { _statusVisStationId       = (Just . fromIntegral . (_unInformationStationId . _statusInfoId . _statusCommon)) status
                             , _statusVisLastReported    = status ^. statusLastReported
                             , _statusVisChargingStation = status ^. statusIsChargingStation
                             , _statusVisBikesAvailable  = fromIntegral (status ^. statusNumBikesAvailable)
                             , _statusVisBikesDisabled   = fromIntegral (status ^. statusNumBikesDisabled)
                             , _statusVisDocksAvailable  = fromIntegral (status ^. statusNumDocksAvailable)
                             , _statusVisDocksDisabled   = fromIntegral (status ^. statusNumDocksDisabled)
                             , _statusVisAvailableBoost  = fromIntegral (status ^. vehicleTypesAvailableBoost)
                             , _statusVisAvailableIconic = fromIntegral (status ^. vehicleTypesAvailableIconic)
                             , _statusVisAvailableEfit   = fromIntegral (status ^. vehicleTypesAvailableEfit)
                             , _statusVisAvailableEfitG5 = fromIntegral (status ^. vehicleTypesAvailableEfitG5)
                             , _statusVisAvailableChloe  = fromIntegral (status ^. vehicleTypesAvailableChloe)
                             , _statusVisAvailableCosmo  = fromIntegral (status ^. vehicleTypesAvailableCosmo)
                             , _statusVisAvailableAstro  = fromIntegral (status ^. vehicleTypesAvailableAstro)
                             , _statusVisAvailableMetro  = fromIntegral (status ^. vehicleTypesAvailableMetro)
                             }


-- | Convert from a slim 'StationStatusVisRow' directly to 'StationStatusVisualization'.
fromVisRowToVisJSON :: Int -> StationStatusVisRow -> StationStatusVisualization
fromVisRowToVisJSON stationId row =
  StationStatusVisualization
    { _statusVisStationId       = Just stationId
    , _statusVisLastReported    = _ssvrLastReported row
    , _statusVisChargingStation = _ssvrIsCharging row
    , _statusVisBikesAvailable  = fromIntegral (_ssvrBikesAvailable row)
    , _statusVisBikesDisabled   = fromIntegral (_ssvrBikesDisabled row)
    , _statusVisDocksAvailable  = fromIntegral (_ssvrDocksAvailable row)
    , _statusVisDocksDisabled   = fromIntegral (_ssvrDocksDisabled row)
    , _statusVisAvailableBoost  = fromIntegral (_ssvrAvailableBoost row)
    , _statusVisAvailableIconic = fromIntegral (_ssvrAvailableIconic row)
    , _statusVisAvailableEfit   = fromIntegral (_ssvrAvailableEfit row)
    , _statusVisAvailableEfitG5 = fromIntegral (_ssvrAvailableEfitG5 row)
    , _statusVisAvailableChloe  = fromIntegral (_ssvrAvailableChloe row)
    , _statusVisAvailableCosmo  = fromIntegral (_ssvrAvailableCosmo row)
    , _statusVisAvailableAstro  = fromIntegral (_ssvrAvailableAstro row)
    , _statusVisAvailableMetro  = fromIntegral (_ssvrAvailableMetro row)
    }


generateJsonDataSource :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader TimeZone :> es, IOE :> es) => Maybe Int -> Maybe LocalTime -> Maybe LocalTime -> Eff es [StationStatusVisualization]
generateJsonDataSource (Just stationId) startTime endTime = do
  logDebug $ "Generating JSON data source for station " <> showt stationId <> ": " <> (T.pack . show) startTime <> " to " <> (T.pack . show) endTime
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let range = enforceTimeRangeBounds params
  result <- statusBetweenVisDedup stationId (localTimeToUTC tz (earliestTime range)) (localTimeToUTC tz (latestTime range))

  pure $ map (fromVisRowToVisJSON stationId) result

generateJsonDataSource Nothing startTime endTime = do
  logDebug $ "Generating JSON data source for system: " <> " " <> (T.pack . show) startTime <> " to " <> (T.pack . show) endTime
  tz <- ask @TimeZone
  maxIntervals <- asks serverMaxIntervals
  currentUtc <- liftIO getCurrentTime

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let rangeBounded = enforceTimeRangeBounds params
  let start = localTimeToUTC tz (earliestTime rangeBounded)
  let end = localTimeToUTC tz (latestTime rangeBounded)
  let rangeIncrement = secondsPerIntervalForRange start end maxIntervals
      intervalMins   = max 1 (div rangeIncrement 60)

  logDebug $ "Start: " <> (T.pack . show) start <> ", end: " <> (T.pack . show) end <> ", increment: " <> (T.pack . show) rangeIncrement <> "s"
  statusAtRange <- querySystemStatusAtRangeQ start end intervalMins
  (pure . map toVisualization) statusAtRange
  where
    toVisualization st =
      let bikeTypes = st ^. _6
      in StationStatusVisualization
            { _statusVisStationId       = Nothing
            , _statusVisLastReported    = st ^. _1 -- Just use the latest time.
            , _statusVisChargingStation = True
            , _statusVisBikesAvailable  = st ^. _2 & fromIntegral
            , _statusVisBikesDisabled   = st ^. _3 & fromIntegral
            , _statusVisDocksAvailable  = st ^. _4 & fromIntegral
            , _statusVisDocksDisabled   = st ^. _5 & fromIntegral
            , _statusVisAvailableBoost  = fromIntegral (_availableBoost  bikeTypes)
            , _statusVisAvailableIconic = fromIntegral (_availableIconic bikeTypes)
            , _statusVisAvailableEfit   = fromIntegral (_availableEfit   bikeTypes)
            , _statusVisAvailableEfitG5 = fromIntegral (_availableEfitG5 bikeTypes)
            , _statusVisAvailableChloe  = fromIntegral (_availableChloe  bikeTypes)
            , _statusVisAvailableCosmo  = fromIntegral (_availableCosmo  bikeTypes)
            , _statusVisAvailableAstro  = fromIntegral (_availableAstro  bikeTypes)
            , _statusVisAvailableMetro  = fromIntegral (_availableMetro  bikeTypes)
            }


generateJsonDataSourceIntegral :: (Database :> es, Reader TimeZone :> es, IOE :> es) => Maybe Int -> Maybe LocalTime -> Maybe LocalTime -> Eff es [StatusIntegral]
generateJsonDataSourceIntegral stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let range = enforceTimeRangeBounds params

  queryIntegratedStatus
    (StatusVariationQuery (fromIntegral <$> stationId)
      [ EarliestTime (localTimeToUTC tz (earliestTime  range))
      , LatestTime (localTimeToUTC tz (latestTime range))
      ]
    )


generateJsonDataSourceFactor :: (Database :> es, Reader TimeZone :> es, IOE :> es) => Maybe Int -> Maybe LocalTime -> Maybe LocalTime -> Eff es [StatusFactor]
generateJsonDataSourceFactor stationId startTime endTime = do
  tz <- ask @TimeZone
  currentUtc <- liftIO getCurrentTime

  let params = StatusDataParams tz currentUtc (TimePair startTime endTime tz currentUtc)
  let range = enforceTimeRangeBounds params

  queryStatusFactors
    (StatusVariationQuery (fromIntegral <$> stationId)
      [ EarliestTime (localTimeToUTC tz (earliestTime  range))
      , LatestTime (localTimeToUTC tz (latestTime range))
      ]
    )
