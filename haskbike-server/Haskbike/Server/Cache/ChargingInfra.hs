{-# LANGUAGE OverloadedStrings #-}

-- | In-memory bounded TTL + single-flight cache for the
-- @comp-charging-infrastructure@ endpoint.
--
-- Strategy: bucket the requested timestamp to a 5-minute boundary, then
-- key a bounded 'TtlCache' (up to 32 entries, 5-minute TTL) on the
-- bucketed timestamp. Concurrent users hitting "now" within the same
-- 5-minute window coalesce onto a single in-flight DB query (single-flight),
-- and occasional historical @?time=@ requests occupy their own slots without
-- evicting the hot "now" entry.
module Haskbike.Server.Cache.ChargingInfra
     ( ChargingInfraCache
     , ChargingInfraCacheEntry (..)
     , chargingInfraBucket
     , chargingInfraMaxEntries
     , chargingInfraTtl
     , lookupOrFillChargingInfra
     , newChargingInfraCache
     ) where

import           Data.Int                      ( Int32 )
import           Data.Time                     ( NominalDiffTime, UTCTime )
import           Data.Time.Extras              ( floorUtcToBucket )

import           Effectful

import           Haskbike.Database.Expressions ( queryChargingInfrastructure )
import           Haskbike.Effects.Database     ( Database )
import           Haskbike.Server.Cache.TTL     ( TtlCache, lookupOrFillMaybe, newTtlCache )


-- | Kept for backwards-compatibility with callers inspecting entry metadata.
data ChargingInfraCacheEntry where
  ChargingInfraCacheEntry ::
    { cieBucketedAt :: !UTCTime           -- ^ bucketed @atTime@ used as the cache key
    , cieCachedAt   :: !UTCTime           -- ^ wall-clock time when this entry was filled
    , cieValue      :: !(Int32, Int32)    -- ^ @(stationCount, dockCount)@
    } -> ChargingInfraCacheEntry
  deriving Show

-- | Bounded multi-entry TTL cache with single-flight deduplication.
-- Historical timestamps get their own bounded slots and never evict the
-- hot "now" entry.
newtype ChargingInfraCache = ChargingInfraCache (TtlCache UTCTime (Int32, Int32))

-- | Bucket size for the cache key (5 minutes).
chargingInfraBucket :: NominalDiffTime
chargingInfraBucket = 300

-- | Time-to-live for a cache entry (5 minutes).
chargingInfraTtl :: NominalDiffTime
chargingInfraTtl = 300

-- | Maximum number of distinct bucketed timestamps held in memory.
chargingInfraMaxEntries :: Int
chargingInfraMaxEntries = 32

newChargingInfraCache :: MonadIO m => m ChargingInfraCache
newChargingInfraCache =
  ChargingInfraCache <$> newTtlCache chargingInfraMaxEntries chargingInfraTtl

-- | Look up the cached @(stationCount, dockCount)@ pair for the given
-- timestamp; on miss or expired entry, coalesce concurrent callers via
-- single-flight and run 'queryChargingInfrastructure' once.
--
-- Returns 'Nothing' iff the underlying SQL query returns 'Nothing'; the
-- 'Nothing' path is NOT cached.
lookupOrFillChargingInfra
  :: (Database :> es, IOE :> es)
  => ChargingInfraCache -> UTCTime -> Eff es (Maybe (Int32, Int32))
lookupOrFillChargingInfra (ChargingInfraCache cache) atTime = do
  let bucketed = floorUtcToBucket chargingInfraBucket atTime
  lookupOrFillMaybe cache bucketed (queryChargingInfrastructure bucketed)
