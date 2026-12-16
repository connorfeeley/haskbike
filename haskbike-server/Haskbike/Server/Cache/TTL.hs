{-# LANGUAGE OverloadedStrings #-}

-- | Bounded, in-memory TTL cache with single-flight coalescing.
--
-- Concurrent misses for the same key share a single in-flight computation
-- via a 'TMVar', preventing thundering-herd DB queries when a bucket rolls
-- over or expires. Bounded by 'ttlMaxEntries' with expired-first,
-- earliest-expiry eviction so historical lookups cannot grow memory
-- unboundedly or evict hot keys prematurely.
module Haskbike.Server.Cache.TTL
     ( CacheEntry (..)
     , TtlCache
     , cacheControlForRange
     , cacheControlHistorical
     , cacheControlLive
     , lookupOrFill
     , lookupOrFillMaybe
     , newTtlCache
     ) where

import           Control.Concurrent.STM ( TMVar, TVar, atomically, modifyTVar', newEmptyTMVar, newTVarIO, putTMVar,
                                          readTMVar, readTVar, tryPutTMVar, writeTVar )
import           Control.Exception      ( SomeException, throwIO, toException )

import           Data.Foldable          ( minimumBy )
import qualified Data.Map.Strict        as Map
import           Data.Ord               ( comparing )
import qualified Data.Text              as T
import           Data.Time              ( NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime )

import           Effectful

import           UnliftIO.Exception     ( mask, onException, try )


-- | A cached value together with its absolute expiration time.
data CacheEntry v = CacheEntry
  { ceExpiresAt :: !UTCTime
  , ceValue     :: !v
  } deriving (Show, Eq)

data CacheState k v = CacheState
  { csEntries  :: !(Map.Map k (CacheEntry v))
  , csInflight :: !(Map.Map k (TMVar (Either SomeException (Maybe v))))
  }

-- | Thread-safe bounded TTL cache with single-flight miss deduplication.
data TtlCache k v = TtlCache
  { ttlMaxEntries :: !Int
  , ttlDuration   :: !NominalDiffTime
  , ttlState      :: !(TVar (CacheState k v))
  }

data LookupOutcome v
  = Hit !v
  | Wait !(TMVar (Either SomeException (Maybe v)))
  | Fill !(TMVar (Either SomeException (Maybe v)))


-- | Create a new empty 'TtlCache' with maximum entry count and TTL duration.
newTtlCache :: MonadIO m => Int -> NominalDiffTime -> m (TtlCache k v)
newTtlCache maxEntries duration = liftIO $ do
  st <- newTVarIO (CacheState Map.empty Map.empty)
  pure TtlCache
    { ttlMaxEntries = max 1 maxEntries
    , ttlDuration   = duration
    , ttlState      = st
    }

-- | Look up @k@ in the cache; on miss or expiry, coalesce concurrent callers
-- and run @fill@ once, storing the result for 'ttlDuration'.
lookupOrFill :: (Ord k, IOE :> es)
             => TtlCache k v
             -> k
             -> Eff es v
             -> Eff es v
lookupOrFill cache key fill = do
  mRes <- lookupOrFillMaybe cache key (Just <$> fill)
  case mRes of
    Just v  -> pure v
    Nothing -> liftIO $ throwIO (userError "TtlCache.lookupOrFill: unexpected Nothing")

-- | Like 'lookupOrFill', but allows the fill action to return 'Nothing'
-- without caching the absence while still coalescing concurrent misses.
lookupOrFillMaybe :: (Ord k, IOE :> es)
                  => TtlCache k v
                  -> k
                  -> Eff es (Maybe v)
                  -> Eff es (Maybe v)
lookupOrFillMaybe cache key fill = do
  now <- liftIO getCurrentTime
  outcome <- liftIO $ atomically $ do
    st <- readTVar (ttlState cache)
    case Map.lookup key (csEntries st) of
      Just entry | now < ceExpiresAt entry -> pure (Hit (ceValue entry))
      _ -> case Map.lookup key (csInflight st) of
        Just waitVar -> pure (Wait waitVar)
        Nothing -> do
          myVar <- newEmptyTMVar
          writeTVar (ttlState cache) st { csInflight = Map.insert key myVar (csInflight st) }
          pure (Fill myVar)
  case outcome of
    Hit v -> pure (Just v)
    Wait waitVar -> do
      res <- liftIO $ atomically $ readTMVar waitVar
      case res of
        Left ex -> liftIO (throwIO ex)
        Right v -> pure v
    Fill myVar ->
      mask $ \restore -> do
        let cleanupAbort = liftIO $ atomically $ do
              modifyTVar' (ttlState cache) $ \st ->
                st { csInflight = Map.delete key (csInflight st) }
              _ <- tryPutTMVar myVar (Left (toException (userError "TtlCache fill aborted")))
              pure ()
        res <- try (restore fill) `onException` cleanupAbort
        case res of
          Left ex -> do
            liftIO $ atomically $ do
              modifyTVar' (ttlState cache) $ \st ->
                st { csInflight = Map.delete key (csInflight st) }
              putTMVar myVar (Left ex)
            liftIO (throwIO ex)
          Right mVal -> do
            doneAt <- liftIO getCurrentTime
            let !expiresAt = addUTCTime (ttlDuration cache) doneAt
            liftIO $ atomically $ do
              modifyTVar' (ttlState cache) $ \st ->
                let inflight' = Map.delete key (csInflight st)
                    entries'  = case mVal of
                      Nothing -> csEntries st
                      Just !v -> insertBounded (ttlMaxEntries cache) doneAt key (CacheEntry expiresAt v) (csEntries st)
                in CacheState entries' inflight'
              putTMVar myVar (Right mVal)
            pure mVal


-- | Insert into a bounded map, evicting expired entries first and then the
-- entry with the earliest expiry if still over capacity.
insertBounded :: Ord k => Int -> UTCTime -> k -> CacheEntry v -> Map.Map k (CacheEntry v) -> Map.Map k (CacheEntry v)
insertBounded maxEntries now k entry m =
  let m1 = Map.insert k entry m
  in if Map.size m1 <= maxEntries
     then m1
     else
       let mFresh = Map.filter (\e -> now < ceExpiresAt e) m1
       in if Map.size mFresh <= maxEntries
          then mFresh
          else
            let (oldestKey, _) = minimumBy (comparing (ceExpiresAt . snd)) (Map.toList mFresh)
            in Map.delete oldestKey mFresh


-- * HTTP Cache-Control helpers

-- | Cache-Control header value for live/rolling endpoints.
cacheControlLive :: T.Text
cacheControlLive = "public, max-age=20, stale-while-revalidate=40"

-- | Cache-Control header value for closed historical ranges.
cacheControlHistorical :: T.Text
cacheControlHistorical = "public, max-age=3600"

-- | Choose an HTTP @Cache-Control@ header value based on whether the requested
-- end timestamp is closed in the past (>5 minutes before @now@) or rolling/live.
cacheControlForRange :: UTCTime -> Maybe UTCTime -> T.Text
cacheControlForRange now (Just endUtc)
  | diffUTCTime now endUtc > 300 = cacheControlHistorical
cacheControlForRange _ _ = cacheControlLive
