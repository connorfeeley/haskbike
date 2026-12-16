{-# LANGUAGE OverloadedStrings #-}

-- | Server-wide in-memory TTL + single-flight caches for hot endpoints.
--
-- Initialized inside 'Haskbike.Server.serveVisualization' and injected via
-- @Reader ServerCaches@ so 'Haskbike.ServerConfig.ServerConfig' stays
-- backwards-compatible with external callers.
module Haskbike.Server.Cache.ServerCaches
     ( ServerCaches (..)
     , newServerCaches
     ) where

import           Data.Time                                      ( UTCTime )

import           Effectful                                      ( MonadIO )

import           Haskbike.Server.Cache.TTL                      ( TtlCache, newTtlCache )
import           Haskbike.Server.Data.FastJSON                  ( PreEncodedJSON )
import           Haskbike.Server.LatestQueries                  ( LatestQueries )
import           Haskbike.Server.Page.SystemStatusVisualization ( SystemStatusVisualizationInfo )


data ServerCaches = ServerCaches
  { scLatestQueries       :: !(TtlCache () LatestQueries)
  , scStationListNow      :: !(TtlCache () PreEncodedJSON)
  , scSystemStatusNow     :: !(TtlCache () SystemStatusVisualizationInfo)
  , scStationOccupancyNow :: !(TtlCache (UTCTime, UTCTime) PreEncodedJSON)
  }

newServerCaches :: MonadIO m => m ServerCaches
newServerCaches = do
  latestQ  <- newTtlCache 1  15 -- 15s TTL for /components/latest-queries
  stnList  <- newTtlCache 1  20 -- 20s TTL for /data/station-list (now)
  sysStat  <- newTtlCache 1  20 -- 20s TTL for /visualization/system-status (now)
  stnOcc   <- newTtlCache 16 30 -- 30s TTL for /data/station-occupancy (bucketed ranges)
  pure ServerCaches
    { scLatestQueries       = latestQ
    , scStationListNow      = stnList
    , scSystemStatusNow     = sysStat
    , scStationOccupancyNow = stnOcc
    }
