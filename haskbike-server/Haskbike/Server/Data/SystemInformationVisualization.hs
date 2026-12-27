-- | Module for generating the data for the SystemInformation visualization.

module Haskbike.Server.Data.SystemInformationVisualization where

import           Data.Aeson
import qualified Data.Aeson.Encoding                            as E
import           Data.Time

import           Effectful
import           Effectful.Reader.Static                        ( Reader, ask )

import           GHC.Generics                                   ( Generic )

import           Haskbike.Database.Operations.SystemInformation
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Effects.Database                      ( Database )


-- | Type representing a the visualization data for a BikeShare station's status.
data SystemInformationCountVisualization where
  SystemInformationCountVisualization :: { _sysInfCntVisReported        :: !UTCTime
                                         , _sysInfCntVisStationCount    :: !Int
                                         , _sysInfCntVisMechanicalCount :: !Int
                                         , _sysInfCntVisEbikeCount      :: !Int
                                         } -> SystemInformationCountVisualization
  deriving (Show, Generic, Eq, Ord)

instance ToJSON SystemInformationCountVisualization where
  toJSON station =
    object [ "Reported"         .= _sysInfCntVisReported        station
           , "Station Count"    .= _sysInfCntVisStationCount    station
           , "Mechanical Count" .= _sysInfCntVisMechanicalCount station
           , "E-Bike Count"     .= _sysInfCntVisEbikeCount      station
           ]

  toEncoding station =
    pairs ( "Reported"                 .= _sysInfCntVisReported        station
         <> E.pair "Station Count"    (E.int (_sysInfCntVisStationCount    station))
         <> E.pair "Mechanical Count" (E.int (_sysInfCntVisMechanicalCount station))
         <> E.pair "E-Bike Count"     (E.int (_sysInfCntVisEbikeCount      station))
          )

-- | Convert from the Beam StationStatus type to SystemInformationVisualization
fromBeamSysInfoCntToVisJSON :: SystemInformationCount -> SystemInformationCountVisualization
fromBeamSysInfoCntToVisJSON sysInfCnt =
  SystemInformationCountVisualization { _sysInfCntVisReported        = (_sysInfKeyReported . _sysInfCntKey) sysInfCnt
                                      , _sysInfCntVisStationCount    = fromIntegral (_sysInfCntStationCount sysInfCnt)
                                      , _sysInfCntVisMechanicalCount = fromIntegral (_sysInfCntMechanicalCount sysInfCnt)
                                      , _sysInfCntVisEbikeCount      = fromIntegral (_sysInfCntEbikeCount sysInfCnt)
                                      }


generateJsonDataSourceSysInfo :: (Database :> es, Reader TimeZone :> es)
                              => Maybe LocalTime -> Maybe LocalTime -> Eff es [SystemInformationCountVisualization]
generateJsonDataSourceSysInfo startTime endTime = do
  tz <- ask @TimeZone
  let toUtc = fmap (localTimeToUTC tz)
  result <- queryLatestSystemInfo (toUtc startTime) (toUtc endTime)

  pure $ map fromBeamSysInfoCntToVisJSON result
