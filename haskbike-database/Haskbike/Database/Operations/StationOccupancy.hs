{-# LANGUAGE DeriveAnyClass #-}

-- | Database queries and expressions for station occupancy.

module Haskbike.Database.Operations.StationOccupancy
     ( OccupancyCacheDb (..)
     , lookupStationOccupancy
     , occupancyCacheBucket
     , occupancyCacheDb
     , queryStationOccupancy
     , queryStationOccupancyBucketed
     , queryStationOccupancyE
     , stationOccupancyE
     , warmStationOccupancyAllStations
     ) where

import           Control.Lens                                hiding ( reuse, (<.) )

import           Data.Int                                    ( Int32 )
import qualified Data.Text                                   as T
import           Data.Time
import           Data.Time.Extras                            ( ceilingUtcToBucket, floorUtcToBucket )

import           Database.Beam                               hiding ( Database )
import qualified Database.Beam                               as Beam
import           Database.Beam.Backend.SQL.BeamExtensions    ( MonadBeamInsertReturning )
import           Database.Beam.Postgres                      ( Pg, Postgres )
import qualified Database.Beam.Postgres.Full                 as Pg

import           Effectful

import           Haskbike.Database.BikeShare
import           Haskbike.Database.CustomExpressions         ( currentTimestampUtc_ )
import           Haskbike.Database.Expressions
import           Haskbike.Database.Operations.Utils          ( stationIdCond )
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationOccupancy
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                   ( Database, withPostgres, withPostgresTransaction )
import           Haskbike.Effects.Log                        ( Log, logDebug )

-- | PostgreSQL GREATEST and LEAST.
greatest_, least_ :: QGenExpr ctx Postgres s a -> QGenExpr ctx Postgres s a -> QGenExpr ctx Postgres s a
greatest_ = customExpr_ (\a b -> "GREATEST(" <> a <> ", " <> b <> ")")
least_    = customExpr_ (\a b -> "LEAST("    <> a <> ", " <> b <> ")")


-- | Standalone Beam database view joining @station_occupancy_buckets@ with
-- @station_occupancy@ and @station_information@ without altering the migrated
-- @V007.BikeshareDb@ schema signature.
data OccupancyCacheDb f = OccupancyCacheDb
  { _occCacheBuckets     :: f (TableEntity StationOccupancyBucketT)
  , _occCacheOccupancy   :: f (TableEntity StationOccupancyT)
  , _occCacheInformation :: f (TableEntity StationInformationT)
  } deriving (Generic, Beam.Database Postgres)

occupancyCacheDb :: DatabaseSettings Postgres OccupancyCacheDb
occupancyCacheDb = defaultDbSettings `withDbModification`
  (dbModification :: DatabaseModification (DatabaseEntity Postgres OccupancyCacheDb) Postgres OccupancyCacheDb)
  { _occCacheBuckets     = stnOccupancyBucketModification
  , _occCacheOccupancy   = stnOccupancyModification
  , _occCacheInformation = stationInformationModification
  }


-- | Query how long each station has been both empty and full for.
stationOccupancyE :: Integral a
                  => Maybe a -> UTCTime -> UTCTime
                  -> Q Postgres BikeshareDb s ( StationInformationT (QGenExpr QValueContext Postgres s)
                                              , (QGenExpr QValueContext Postgres s (Maybe Int32), QGenExpr QValueContext Postgres s (Maybe Int32))
                                              )
stationOccupancyE = stationOccupancyThreshE 0 0

-- | Single-pass @LEAD@-only occupancy calculation with @CROSS JOIN LATERAL@
-- lookup of each station's latest 'StationInformation' at or before @endTime@.
--
-- Scans @station_status@ once over @[startTime - 12h, endTime + 1h]@, computes
-- @next_reported = LEAD(last_reported, 1, endTime)@ in a single window pass,
-- aggregates @empty_sec@ and @full_sec@ (returning @NULL@ when a station never
-- touched either threshold within @[startTime, endTime]@, matching legacy
-- semantics), filters to stations with at least one status inside
-- @[startTime, endTime]@ via @BOOL_OR@, and joins @station_information@ via
-- @LATERAL (... ORDER BY reported DESC, id DESC LIMIT 1)@.
stationOccupancyThreshE :: Integral a
                        => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                        -> Q Postgres BikeshareDb s ( StationInformationT (QGenExpr QValueContext Postgres s)
                                                    , (QGenExpr QValueContext Postgres s (Maybe Int32), QGenExpr QValueContext Postgres s (Maybe Int32))
                                                    )
stationOccupancyThreshE emptyThresh fullThresh stationId startTime endTime = do
  let scanStart = addUTCTime (-12 * 60 * 60) startTime
      scanEnd   = addUTCTime (  1 * 60 * 60) endTime
      windowed =
        withWindow_
          (\s -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) s))
                        (orderPartitionBy_ ( (asc_ . _statusLastReported . _statusCommon) s
                                           , (asc_ . _unInformationReported . _statusInfoId . _statusCommon) s
                                           ))
                        noBounds_)
          (\s w ->
            ( (_unInformationStationId . _statusInfoId . _statusCommon) s
            , s ^. statusLastReported
            , s ^. statusNumBikesAvailable
            , s ^. statusNumDocksAvailable
            , leadWithDefault_ (s ^. statusLastReported) (val_ (1 :: Int32)) (val_ endTime) `over_` w
            ))
          (filter_ (\s -> between_ (s ^. statusLastReported) (val_ scanStart) (val_ scanEnd) &&.
                          stationIdCond stationId s)
                   (all_ (bikeshareDb ^. bikeshareStationStatus)))

  (sid, hasRowInRange, hasInteresting, emptySum, fullSum) <-
    aggregate_ (\(sId, lr, bikes, docks, nextLr) ->
      let interesting = any_ (sqlBool_ ((bikes <=. val_ emptyThresh ||. docks <=. val_ fullThresh) &&.
                                        lr <. val_ endTime &&.
                                        nextLr >=. val_ startTime))
          periodStart = greatest_ lr (val_ startTime)
          periodEnd   = least_ nextLr (val_ endTime)
          emptyS      = cast_ (fromMaybe_ (val_ (0 :: Int32))
                          (sum_ (ifThenElse_ (bikes ==. val_ emptyThresh) (as_ @Int32 (timeDelta periodEnd periodStart)) (val_ (0 :: Int32)))
                            `filterWhere_` (periodStart <. periodEnd))) int
          fullS       = cast_ (fromMaybe_ (val_ (0 :: Int32))
                          (sum_ (ifThenElse_ (docks ==. val_ fullThresh) (as_ @Int32 (timeDelta periodEnd periodStart)) (val_ (0 :: Int32)))
                            `filterWhere_` (periodStart <. periodEnd))) int
      in ( group_ sId
         , any_ (sqlBool_ (between_ lr (val_ startTime) (val_ endTime)))
         , interesting
         , emptyS
         , fullS
         ))
      windowed

  guard_' hasRowInRange

  let emptySec = ifThenElse_ (isTrue_ hasInteresting) (just_ emptySum) nothing_
      fullSec  = ifThenElse_ (isTrue_ hasInteresting) (just_ fullSum)  nothing_

  info <- Pg.lateral_ sid $ \sid' ->
    limit_ 1 $
    orderBy_ (\inf -> (desc_ (_infoReported inf), desc_ (_infoId inf))) $ do
      inf <- all_ (bikeshareDb ^. bikeshareStationInformation)
      guard_ (_infoStationId inf ==. sid' &&. _infoReported inf <=. val_ endTime)
      pure inf

  pure (info, (emptySec, fullSec))


-- * Functions for querying station occupancy and caching results.

cacheStationOccupancy :: Integral a
                      => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                      -> SqlInsert Postgres StationOccupancyT
cacheStationOccupancy emptyThresh fullThresh stationId startT endT =
    -- Can't return 'default_' from a query, so have to only insert specific columns with 'insertOnly'
    Pg.insertOnlyOnConflict (bikeshareDb ^. bikeshareStationOccupancy)
                            (\occ -> ( _stnOccInfo         occ
                                     , _stnOccRangeStart   occ
                                     , _stnOccRangeEnd     occ
                                     , _stnOccEmptyThresh  occ
                                     , _stnOccFullThresh   occ
                                     , _stnOccEmptySec     occ
                                     , _stnOccFullSec      occ
                                     ))
    (insertFrom (do
      (info, (empty, full)) <- stationOccupancyThreshE emptyThresh fullThresh stationId startT endT
      pure ( primaryKey info
           , as_ @UTCTime $ val_ startT
           , as_ @UTCTime $ val_ endT
           , as_ @Int32   $ val_ emptyThresh
           , as_ @Int32   $ val_ fullThresh
           , empty
           , full
           )))
    -- Referring to the constraint by name avoids Beam nested-key column resolution
    -- mismatches (42P10). The constraint itself is created idempotently by
    -- @extraOccupancyKeyMigrations@.
    (Pg.conflictingConstraint "uniq_station_occupancy") Pg.onConflictUpdateAll


-- | Mark an all-stations occupancy cache bucket as completely filled in
-- @station_occupancy_buckets@.
markOccupancyBucketFilled :: MonadBeam Postgres m
                          => UTCTime -> UTCTime -> Int32 -> Int32 -> m ()
markOccupancyBucketFilled startT endT emptyThresh fullThresh =
  runInsert $
    Pg.insertOnConflict (_occCacheBuckets occupancyCacheDb)
      (insertExpressions
        [ StationOccupancyBucket (val_ startT) (val_ endT) (val_ emptyThresh) (val_ fullThresh) currentTimestampUtc_ ])
      (Pg.conflictingFields primaryKey)
      (Pg.onConflictUpdateInstead _occBucketFilledAt)


-- | Lookup station occupancy record from cache table.
--
-- For @stationId = Nothing@ (all-stations queries), joins against
-- @station_occupancy_buckets@ so a prior single-station fill can never poison
-- an all-stations lookup with partial results.
lookupStationOccupancy :: Integral a
                       => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                       -> Q Postgres OccupancyCacheDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationOccupancyT (QExpr Postgres s))
lookupStationOccupancy emptyThresh fullThresh (Just sid) startT endT = do
  occupancy <- all_ (_occCacheOccupancy occupancyCacheDb)
  guard_ (_stnOccRangeStart  occupancy ==. val_ startT &&.
          _stnOccRangeEnd    occupancy ==. val_ endT   &&.
          _stnOccEmptyThresh occupancy ==. val_ emptyThresh &&.
          _stnOccFullThresh  occupancy ==. val_ fullThresh &&.
          (_unInformationStationId . _stnOccInfo) occupancy ==. val_ (fromIntegral sid))
  info <- join_' (_occCacheInformation occupancyCacheDb) (\inf ->
            _stnOccInfo occupancy `references_'` inf)
  pure (info, occupancy)
lookupStationOccupancy emptyThresh fullThresh Nothing startT endT = do
  bucket <- all_ (_occCacheBuckets occupancyCacheDb)
  guard_ (_occBucketRangeStart  bucket ==. val_ startT &&.
          _occBucketRangeEnd    bucket ==. val_ endT   &&.
          _occBucketEmptyThresh bucket ==. val_ emptyThresh &&.
          _occBucketFullThresh  bucket ==. val_ fullThresh)
  occupancy <- join_ (_occCacheOccupancy occupancyCacheDb) (\occ ->
                 _stnOccRangeStart  occ ==. _occBucketRangeStart  bucket &&.
                 _stnOccRangeEnd    occ ==. _occBucketRangeEnd    bucket &&.
                 _stnOccEmptyThresh occ ==. _occBucketEmptyThresh bucket &&.
                 _stnOccFullThresh  occ ==. _occBucketFullThresh  bucket)
  info <- join_' (_occCacheInformation occupancyCacheDb) (\inf ->
            _stnOccInfo occupancy `references_'` inf)
  pure (info, occupancy)


-- | Fill @station_occupancy@ (and @station_occupancy_buckets@ when @stationId = Nothing@)
-- and return the resulting @(StationInformation, StationOccupancy)@ rows.
fillStationOccupancyBeam :: Integral a
                         => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                         -> Pg [(StationInformation, StationOccupancy)]
fillStationOccupancyBeam emptyThresh fullThresh stationId startT endT = do
  runInsert $ cacheStationOccupancy emptyThresh fullThresh stationId startT endT
  case stationId of
    Nothing -> markOccupancyBucketFilled startT endT emptyThresh fullThresh
    Just _  -> pure ()
  runSelectReturningList . select $ lookupStationOccupancy emptyThresh fullThresh stationId startT endT


-- | Query the station occupancy, either returning cached data or caching it
-- and returning the result.
--
-- The lookup is done OUTSIDE the cache-fill transaction so concurrent
-- callers see each other's committed fills and don't all redo the
-- expensive calculation. Single-station fills never mark a bucket complete in
-- @station_occupancy_buckets@, preventing partial cache poisoning on subsequent
-- all-stations lookups. Logs each call as
-- @[occupancy-cache] HIT|MISS station=... start=... end=... rows=N@
-- at Debug severity (visible with @just serve --log-database@).
queryStationOccupancy :: (Database :> es, Log :> es, Integral a, Show a)
                      => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                      -> Eff es [(StationInformation, StationOccupancy)]
queryStationOccupancy emptyThresh fullThresh stationId startT endT = do
  let tag = T.pack $ "station=" <> show stationId
                  <> " start=" <> show startT
                  <> " end="   <> show endT
  -- Read-only lookup; no transaction.
  cached <- withPostgres $ runSelectReturningList . select $
              lookupStationOccupancy emptyThresh fullThresh stationId startT endT
  case cached of
    [] -> do
      logDebug $ "[occupancy-cache] MISS " <> tag
      result <- withPostgresTransaction $ do
        -- Re-check inside transaction in case another caller filled while we waited.
        cached' <- runSelectReturningList . select $
                     lookupStationOccupancy emptyThresh fullThresh stationId startT endT
        case cached' of
          [] -> fillStationOccupancyBeam emptyThresh fullThresh stationId startT endT
          xs -> pure xs
      logDebug $ "[occupancy-cache] FILLED " <> tag <> " rows=" <> T.pack (show (length result))
      pure result
    xs -> do
      logDebug $ "[occupancy-cache] HIT " <> tag <> " rows=" <> T.pack (show (length xs))
      pure xs

-- | Bucket size used by 'queryStationOccupancyBucketed' and
-- 'warmStationOccupancyAllStations' when keying the @station_occupancy@
-- cache. Requests landing inside the same bucket pair share a cache entry.
--
-- 1 hour is small enough to be invisible on the long-range visualizations
-- this cache feeds, and large enough to collapse the per-microsecond
-- @now()@-style ranges that the UI tends to generate into a small number
-- of distinct keys.
occupancyCacheBucket :: NominalDiffTime
occupancyCacheBucket = 3600

-- | 'queryStationOccupancy', but with @startT@ floored and @endT@ ceilinged
-- to 'occupancyCacheBucket' boundaries before lookup. Prefer this from
-- HTTP handlers: per-request unique ranges (e.g. anything derived from
-- @now()@) collide on a hour-aligned key, turning the second-and-later
-- request for the same hour into a cache hit.
--
-- Returned data covers AT LEAST the requested range (by up to one bucket
-- on each end). For day- or week-scale visualizations this is invisible.
queryStationOccupancyBucketed :: (Database :> es, Log :> es, Integral a, Show a)
                              => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                              -> Eff es [(StationInformation, StationOccupancy)]
queryStationOccupancyBucketed emptyThresh fullThresh stationId startT endT =
  queryStationOccupancy emptyThresh fullThresh stationId
    (floorUtcToBucket   occupancyCacheBucket startT)
    (ceilingUtcToBucket occupancyCacheBucket endT)

-- | Pre-populate the @station_occupancy@ cache for every station for the
-- bucket-aligned range @[floor(end - span), ceiling(end)]@ and mark the bucket
-- complete in @station_occupancy_buckets@. Idempotent: the underlying
-- @INSERT ... ON CONFLICT@ updates the rows in place.
--
-- Intended for periodic invocation (cron / systemd timer) so the request
-- path always hits the cache.
warmStationOccupancyAllStations :: Database :> es
                                => Int32 -> Int32 -> UTCTime -> NominalDiffTime
                                -> Eff es ()
warmStationOccupancyAllStations emptyThresh fullThresh anchorEnd spanSec = do
  let endBucket   = ceilingUtcToBucket occupancyCacheBucket anchorEnd
      startBucket = floorUtcToBucket   occupancyCacheBucket (addUTCTime (negate spanSec) anchorEnd)
  withPostgresTransaction $ do
    runInsert $ cacheStationOccupancy emptyThresh fullThresh (Nothing :: Maybe Int32) startBucket endBucket
    markOccupancyBucketFilled startBucket endBucket emptyThresh fullThresh

queryStationOccupancyE :: (Integral a, MonadBeamInsertReturning Postgres m)
                      => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                      -> m [(StationInformation, StationOccupancy)]
queryStationOccupancyE emptyThresh fullThresh stationId startT endT = do
  occLookup <- runSelectReturningList . select $ lookupStationOccupancy emptyThresh fullThresh stationId startT endT
  case occLookup of
    -- No cached data found: calculate, store, and return it.
    [] -> do
      runInsert $ cacheStationOccupancy emptyThresh fullThresh stationId startT endT
      case stationId of
        Nothing -> markOccupancyBucketFilled startT endT emptyThresh fullThresh
        Just _  -> pure ()
      runSelectReturningList . select $ lookupStationOccupancy emptyThresh fullThresh stationId startT endT

    -- Cached data found: return it.
    xs -> pure xs
