{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DerivingStrategies    #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Route definitions for the data API.

module Haskbike.Server.Routes.Data
     ( CSV
     , DataAPI (..)
     ) where

import           Data.ByteString.Lazy                                ( ByteString )
import           Data.Text                                           ( Text )
import           Data.Time

import           GHC.Generics                                        ( Generic )

import           Haskbike.Server.Data.FastJSON                       ( FastChargingEvent, FastDockingEventsCount,
                                                                       FastStatusFactor, FastStatusIntegral,
                                                                       PreEncodedJSON )
import           Haskbike.Server.Data.StationStatusVisualization
import           Haskbike.Server.Data.SystemInformationVisualization

import qualified Network.HTTP.Media                                  as M

import           Servant


-- | Content type for @text/csv; charset=utf-8@ so WAI gzip and Nginx Brotli
-- compress CSV responses (unlike @application/octet-stream@).
data CSV

instance Accept CSV where
  contentType _ = "text" M.// "csv" M./: ("charset", "utf-8")

instance MimeRender CSV ByteString where
  mimeRender _ = id


-- | Data API endpoint.
data DataAPI mode where
  DataAPI ::
    { dataForStation :: mode :-
      "data" :>
        "station-status"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [StationStatusVisualization])
    , integralsForStation :: mode :-
      "data" :>
        "station-status" :> "integral"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [FastStatusIntegral])
    , factorsForStation :: mode :-
      "data" :>
        "station-status" :> "factor"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [FastStatusFactor])
    , systemInfoData :: mode :-
      "data" :>
        "system-information"
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [SystemInformationCountVisualization])
    , performanceCsv :: mode :-
      "data" :>
        "system-status" :> "performance" :> "csv"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[CSV] (Headers '[Header "Content-Disposition" Text, Header "Cache-Control" Text] ByteString)
    , dockingEventsData :: mode :-
      "data" :>
        "events" :> "docking"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [FastDockingEventsCount])
    , chargingEventsData :: mode :-
      "data" :>
        "events" :> "charging"
          :> QueryParam "station-id" Int
          :> QueryParam "start-time" LocalTime
          :> QueryParam "end-time" LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [FastChargingEvent])
    , stationListData :: mode :-
      "data" :>
        "station-list"
          :> QueryParam "time"     LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] PreEncodedJSON)
    , emptyFullData :: mode :-
      "data" :>
        "station-occupancy"
          :> QueryParam "start-time"   LocalTime
          :> QueryParam "end-time"     LocalTime
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] PreEncodedJSON)
    } -> DataAPI mode
  deriving stock Generic
