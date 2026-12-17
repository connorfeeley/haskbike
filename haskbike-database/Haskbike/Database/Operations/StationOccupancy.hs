-- | Database queries and expressions for station occupancy.

module Haskbike.Database.Operations.StationOccupancy
     ( lookupStationOccupancy
     , occupancyCacheBucket
     , queryStationOccupancy
     , queryStationOccupancyBucketed
     , queryStationOccupancyE
     , stationOccupancyE
     , warmStationOccupancyAllStations
     ) where

import           Control.Lens                                hiding ( reuse, (<.) )
import           Control.Monad

import           Data.Int                                    ( Int32 )
import           Data.String                                 ( fromString )
import qualified Data.Text                                   as T
import           Data.Time
import           Data.Time.Extras                            ( ceilingUtcToBucket, floorUtcToBucket )

import           Database.Beam                               hiding ( Database )
import           Database.Beam.Backend.SQL.BeamExtensions    ( MonadBeamInsertReturning )
import           Database.Beam.Postgres                      ( Postgres )
import qualified Database.Beam.Postgres                      as Pg
import qualified Database.Beam.Postgres.Full                 as Pg
import qualified Database.PostgreSQL.Simple                  as PG
import qualified Database.PostgreSQL.Simple.ToField          as PG
import           Database.PostgreSQL.Simple.Transaction      ( withTransaction )

import           Effectful

import           Haskbike.Database.BikeShare
import           Haskbike.Database.Expressions
import           Haskbike.Database.Operations.Utils          ( StationInfoOccRow (..), infoStationIdCond, stationIdCond,
                                                               stationInformationCols, stationOccupancyCols )
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationOccupancy
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                   ( Database, withDbConnection )
import           Haskbike.Effects.Log                        ( Log, logDebug )

-- | PostgreSQL GREATEST and LEAST.
greatest_, least_ :: QGenExpr ctx Postgres s a -> QGenExpr ctx Postgres s a -> QGenExpr ctx Postgres s a
greatest_ = customExpr_ (\a b -> "GREATEST(" <> a <> ", " <> b <> ")")
least_    = customExpr_ (\a b -> "LEAST("    <> a <> ", " <> b <> ")")


-- | Query how long each station has been both empty and full for.
stationOccupancyE :: Integral a
                  => Maybe a -> UTCTime -> UTCTime
                  -> Q Postgres BikeshareDb s ( StationInformationT (QGenExpr QValueContext Postgres s)
                                              , (QGenExpr QValueContext Postgres s (Maybe Int32), QGenExpr QValueContext Postgres s (Maybe Int32))
                                              )
stationOccupancyE = stationOccupancyThreshE 0 0

-- | Query how long each station has been both empty and full for, with variable thresholds for being empty or full.
stationOccupancyThreshE :: Integral a
                        => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                        -> Q Postgres BikeshareDb s ( StationInformationT (QGenExpr QValueContext Postgres s)
                                                    , (QGenExpr QValueContext Postgres s (Maybe Int32), QGenExpr QValueContext Postgres s (Maybe Int32))
                                                    )
stationOccupancyThreshE emptyThresh fullThresh stationId startTime endTime = do
  let statusCount = aggregate_ (\row -> ( group_ ((_unInformationStationId . _statusInfoId . _statusCommon) row)
                                        , as_ @Int32 countAll_
                                        )
                               ) $
                    filter_ (stationIdCond stationId) $
                    filter_ (\row -> between_ (row ^. statusLastReported) (val_ startTime) (val_ endTime)) $
                    all_ (bikeshareDb ^. bikeshareStationStatus)
  let infoStations = Pg.pgNubBy_ _infoStationId $
                     orderBy_ (\inf -> (asc_ (_infoStationId inf), desc_ (_infoReported inf))) $
                     filter_ (\inf -> _infoReported inf <=. val_ endTime) $
                     filter_ (infoStationIdCond stationId) $
                     all_ (bikeshareDb ^. bikeshareStationInformation)

  -- Get station ID and amount of seconds the station was empty and full.
  let emptyFullQuery =
        aggregate_ (\(row, (nReported, _, _), _pReported) ->
                      let period_start = greatest_ (row ^. statusLastReported) (val_ startTime)
                          period_end = least_ nReported (val_ endTime)
                       in ( group_ ((_unInformationStationId . _statusInfoId . _statusCommon) row)
                          -- 0 bikes available means the station is empty
                          , fromMaybe_ 0 (sum_ (ifThenElse_ (row ^. statusNumBikesAvailable ==. val_ emptyThresh)
                                                 (timeDelta period_end period_start) 0
                                               ) `filterWhere_` (period_start <. period_end))
                          -- 0 docks available means the station is full
                          , fromMaybe_ 0 (sum_ (ifThenElse_ (row ^. statusNumDocksAvailable ==. val_ fullThresh)
                                                 (timeDelta period_end period_start) 0
                                               ) `filterWhere_` (period_start <. period_end))
                          )) $
          filter_ (\(row, lead, lag) -> keepRow emptyThresh fullThresh row lead lag) $
          emptyFullRows stationId startTime endTime
  do
    (info, _statusCount') <- do
      -- Get the latest info not newer than the end time.
      info <- infoStations
      -- Join the station info with the status rows counts for each station, always including the info rows.
      (ssId, count) <- leftJoin_'
                       statusCount
                       (\(ssId, statusCount') -> ssId ==?. (info ^. infoStationId) &&?. statusCount' /=?. val_ 0)
      guard_ (isJust_ ssId &&. isJust_ count)
      pure (info, count)

    -- Join the station info with the station empty/full results, always including the info rows.
    (_sId, empty, full) <- leftJoin_'
                           emptyFullQuery
                           (\(sId', _, _) -> sId' ==?. (info ^. infoStationId))

    pure (info, (empty, full))


emptyFullRows :: Integral a
              => Maybe a -> UTCTime -> UTCTime
              -> Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s), (QGenExpr QValueContext Postgres s UTCTime, QGenExpr QValueContext Postgres s Int32, QGenExpr QValueContext Postgres s Int32), (QGenExpr QValueContext Postgres s UTCTime, QGenExpr QValueContext Postgres s Int32, QGenExpr QValueContext Postgres s Int32))
emptyFullRows stationId' startTime' endTime' =
  filter_ (\(row, (lead, _, _), (lag, _, _)) -> (row  ^. statusLastReported) <. val_ endTime' &&.
                                                lead >=. val_ startTime' ||.
                                                (lag  <. val_ startTime' &&. (row ^. statusLastReported) >=. val_ startTime')
          ) $
    withWindow_ (\row -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) row))
                                (orderPartitionBy_
                                 ( (asc_ . _unInformationStationId . _statusInfoId . _statusCommon) row
                                 , (asc_ . _statusLastReported . _statusCommon) row)
                                )
                                noBounds_
                )
                (\row w -> ( row
                           , ( leadWithDefault_ (row ^. statusLastReported     ) (val_ (1 :: Int32)) (val_ endTime')  `over_` w
                             , leadWithDefault_ (row ^. statusNumBikesAvailable) (val_ (1 :: Int32)) (val_ 0) `over_` w
                             , leadWithDefault_ (row ^. statusNumDocksAvailable) (val_ (1 :: Int32)) (val_ 0) `over_` w
                             )
                           , ( lagWithDefault_ (row ^. statusLastReported     ) (val_ (1 :: Int32)) (val_ startTime') `over_` w
                             , lagWithDefault_ (row ^. statusNumBikesAvailable) (val_ (1 :: Int32)) (val_ 0) `over_` w
                             , lagWithDefault_ (row ^. statusNumDocksAvailable) (val_ (1 :: Int32)) (val_ 0) `over_` w
                             )
                           )
                ) $
        filter_ (stationIdCond stationId') $
        filter_ (\row -> between_ (row ^. statusLastReported) (val_ (addUTCTime (-12 * 60 * 60) startTime')) (val_ (addUTCTime (1 * 60 * 60) endTime'))) $
        all_ (bikeshareDb ^. bikeshareStationStatus)

-- * Functions to determine if a row should be considered in occupancy calculation.

keepRow :: (SqlValable (Columnar f Int32), SqlOrd (QGenExpr ctx Postgres s) (Columnar f Int32))
        => HaskellLiteralForQExpr (Columnar f Int32)
        -> HaskellLiteralForQExpr (Columnar f Int32)
        -> StationStatusT f
        -> (C f UTCTime, C f Int32, C f Int32)
        -> (C f UTCTime, C f Int32, C f Int32)
        -> QGenExpr ctx Postgres s Bool
keepRow emptyThresh fullThresh row (leadReported, leadBikes, leadDocks) (lag, lagBikes, lagDocks) =
  keepForEmpty emptyThresh fullThresh row (leadReported, leadBikes, leadDocks) (lag, lagBikes, lagDocks) ||.
  keepForFull  emptyThresh fullThresh row (leadReported, leadBikes, leadDocks) (lag, lagBikes, lagDocks)

-- Keep row if significant to bikes available (empty: == 0) query.
keepForEmpty :: (SqlValable (Columnar f Int32), SqlOrd (QGenExpr ctx Postgres s) (Columnar f Int32))
             => HaskellLiteralForQExpr (Columnar f Int32)
             -> HaskellLiteralForQExpr (Columnar f Int32)
             -> StationStatusT f
             -> (C f UTCTime, C f Int32, C f Int32)
             -> (C f UTCTime, C f Int32, C f Int32)
             -> QGenExpr ctx Postgres s Bool
keepForEmpty emptyThresh _fullThresh row (_leadReported, leadBikes, _leadDocks) (_lagReported, lagBikes, _lagDocks) =
  isEmpty ||. (notEmpty &&. prevEmpty)
  where isEmpty       = (row ^. statusNumBikesAvailable) <=. val_ emptyThresh
        notEmpty      = not_ isEmpty
        prevEmpty     = lagBikes  <=. val_ emptyThresh
        _nextNotEmpty = not_ (leadBikes <=. val_ emptyThresh)

-- Keep row if significant to docks available (full: == 0) query.
keepForFull :: (SqlValable (Columnar f Int32), SqlOrd (QGenExpr ctx Postgres s) (Columnar f Int32))
            => HaskellLiteralForQExpr (Columnar f Int32)
            -> HaskellLiteralForQExpr (Columnar f Int32)
            -> StationStatusT f
            -> (C f UTCTime, C f Int32, C f Int32)
            -> (C f UTCTime, C f Int32, C f Int32)
            -> QGenExpr ctx Postgres s Bool
keepForFull _emptyThresh fullThresh row (_leadReported, _leadBikes, leadDocks) (_lagReported, _lagBikes, lagDocks) =
  isFull ||. (notFull &&. prevFull)
  where isFull       = row ^. statusNumDocksAvailable <=. val_ fullThresh
        notFull      = not_ isFull
        prevFull     = lagDocks  <=. val_ fullThresh
        _nextNotFull = not_ (leadDocks <=. val_ fullThresh )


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
    -- Was 'conflictingFields primaryKey' originally. That emits a column
    -- list whose names didn't match the @uniq_station_occupancy@ unique
    -- constraint at runtime (Beam's resolution of the nested
    -- @PrimaryKey StationInformationT@ inside @_stnOccInfo@ produced
    -- column names that Postgres couldn't bind to the constraint,
    -- yielding @42P10 there is no unique or exclusion constraint
    -- matching the ON CONFLICT specification@). Referring to the
    -- constraint by name is unambiguous. The constraint itself is
    -- created idempotently by @extraOccupancyKeyMigrations@.
    (Pg.conflictingConstraint "uniq_station_occupancy") Pg.onConflictUpdateAll


-- | Lookup station occupancy record from cache table.
lookupStationOccupancy :: Integral a
                       => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                       -> Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationOccupancyT (QExpr Postgres s))
lookupStationOccupancy emptyThresh fullThresh stationId startT endT = do
  occupancy <- all_ (_bikeshareStationOccupancy bikeshareDb)
  guard_' (_stnOccRangeStart occupancy  ==?. val_ startT        &&?.
           _stnOccRangeEnd   occupancy  ==?. val_ endT          &&?.
           _stnOccEmptyThresh occupancy ==?. val_ emptyThresh   &&?.
           _stnOccFullThresh  occupancy ==?. val_ fullThresh
          )

  info <- filter_' (\inf -> _stnOccInfo occupancy `references_'` inf) $
          filter_  (infoStationIdCond stationId) $
          all_ (_bikeshareStationInformation bikeshareDb)
  guard_ (_stnOccInfo occupancy ==. primaryKey info)
  pure (info, occupancy)


-- | Read-only cache lookup for 'station_occupancy'.
--
-- For @stationId = Nothing@ (all-stations queries), requires a matching row in
-- @station_occupancy_buckets@ so a prior single-station fill can never poison an
-- all-stations lookup with partial results.
lookupStationOccupancyPg :: PG.Connection
                         -> Int32 -> Int32 -> Maybe Int32 -> UTCTime -> UTCTime
                         -> IO [(StationInformation, StationOccupancy)]
lookupStationOccupancyPg conn emptyThresh fullThresh (Just sid) startT endT = do
  let sql = fromString $
        "SELECT " <> stationInformationCols "si" <> ", " <> stationOccupancyCols "occ" <> " \
        \FROM station_occupancy occ \
        \JOIN station_information si \
        \  ON si.station_id = occ.station_id \
        \ AND si.reported   = occ.reported \
        \WHERE occ.range_start  = ? \
        \  AND occ.range_end    = ? \
        \  AND occ.empty_thresh = ? \
        \  AND occ.full_thresh  = ? \
        \  AND occ.station_id   = ?"
  map unStationInfoOccRow <$> PG.query conn sql (startT, endT, emptyThresh, fullThresh, sid)
lookupStationOccupancyPg conn emptyThresh fullThresh Nothing startT endT = do
  let sql = fromString $
        "SELECT " <> stationInformationCols "si" <> ", " <> stationOccupancyCols "occ" <> " \
        \FROM station_occupancy_buckets b \
        \JOIN station_occupancy occ \
        \  ON occ.range_start  = b.range_start \
        \ AND occ.range_end    = b.range_end \
        \ AND occ.empty_thresh = b.empty_thresh \
        \ AND occ.full_thresh  = b.full_thresh \
        \JOIN station_information si \
        \  ON si.station_id = occ.station_id \
        \ AND si.reported   = occ.reported \
        \WHERE b.range_start  = ? \
        \  AND b.range_end    = ? \
        \  AND b.empty_thresh = ? \
        \  AND b.full_thresh  = ?"
  map unStationInfoOccRow <$> PG.query conn sql (startT, endT, emptyThresh, fullThresh)

-- | Single-pass occupancy calculation, upsert into @station_occupancy@, and direct
-- join-return of @(StationInformation, StationOccupancy)@ (avoiding double scans of
-- @station_status@, full scans of @station_information@, and post-upsert re-SELECTs).
--
-- When @stationId = Nothing@, also marks the bucket complete in @station_occupancy_buckets@.
fillStationOccupancyPg :: PG.Connection
                       -> Int32 -> Int32 -> Maybe Int32 -> UTCTime -> UTCTime
                       -> IO [(StationInformation, StationOccupancy)]
fillStationOccupancyPg conn emptyThresh fullThresh mStationId startT endT = do
  let scanStart = addUTCTime (-12 * 60 * 60) startT
      scanEnd   = addUTCTime (  1 * 60 * 60) endT
      (sidFilterSql, sidParams) = case mStationId of
        Just sid -> (" AND s.info_station_id = ?", [PG.toField sid])
        Nothing  -> ("", [])
      sql = fromString $
        "WITH windowed AS ( \
        \  SELECT \
        \    s.info_station_id, \
        \    s.last_reported, \
        \    s.num_bikes_available, \
        \    s.num_docks_available, \
        \    LEAD(s.last_reported, 1, ?) OVER (PARTITION BY s.info_station_id ORDER BY s.last_reported ASC, s.info_reported ASC) AS next_reported \
        \  FROM station_status s \
        \  WHERE s.last_reported BETWEEN ? AND ?" <> sidFilterSql <> " \
        \), \
        \agg AS ( \
        \  SELECT \
        \    info_station_id, \
        \    CASE \
        \      WHEN BOOL_OR((num_bikes_available <= ? OR num_docks_available <= ?) AND last_reported < ? AND next_reported >= ?) \
        \      THEN COALESCE( \
        \        SUM( \
        \          CASE WHEN num_bikes_available = ? \
        \               THEN CAST(EXTRACT(EPOCH FROM (LEAST(next_reported, ?) - GREATEST(last_reported, ?))) AS int4) \
        \               ELSE 0 \
        \          END \
        \        ) FILTER (WHERE GREATEST(last_reported, ?) < LEAST(next_reported, ?)), \
        \        0 \
        \      )::int4 \
        \      ELSE NULL \
        \    END AS empty_sec, \
        \    CASE \
        \      WHEN BOOL_OR((num_bikes_available <= ? OR num_docks_available <= ?) AND last_reported < ? AND next_reported >= ?) \
        \      THEN COALESCE( \
        \        SUM( \
        \          CASE WHEN num_docks_available = ? \
        \               THEN CAST(EXTRACT(EPOCH FROM (LEAST(next_reported, ?) - GREATEST(last_reported, ?))) AS int4) \
        \               ELSE 0 \
        \          END \
        \        ) FILTER (WHERE GREATEST(last_reported, ?) < LEAST(next_reported, ?)), \
        \        0 \
        \      )::int4 \
        \      ELSE NULL \
        \    END AS full_sec \
        \  FROM windowed \
        \  GROUP BY info_station_id \
        \  HAVING BOOL_OR(last_reported BETWEEN ? AND ?) \
        \), \
        \upserted AS ( \
        \  INSERT INTO station_occupancy (station_id, reported, range_start, range_end, empty_thresh, full_thresh, empty_sec, full_sec) \
        \  SELECT \
        \    si.station_id, \
        \    si.reported, \
        \    ?, \
        \    ?, \
        \    ?, \
        \    ?, \
        \    agg.empty_sec, \
        \    agg.full_sec \
        \  FROM agg \
        \  CROSS JOIN LATERAL ( \
        \    SELECT info.station_id, info.reported \
        \    FROM station_information info \
        \    WHERE info.station_id = agg.info_station_id \
        \      AND info.reported <= ? \
        \    ORDER BY info.reported DESC, info.id DESC \
        \    LIMIT 1 \
        \  ) si \
        \  ON CONFLICT ON CONSTRAINT uniq_station_occupancy \
        \  DO UPDATE SET \
        \    calculated = EXCLUDED.calculated, \
        \    empty_sec  = EXCLUDED.empty_sec, \
        \    full_sec   = EXCLUDED.full_sec \
        \  RETURNING " <> stationOccupancyCols "" <> " \
        \) \
        \SELECT " <> stationInformationCols "si" <> ", " <> stationOccupancyCols "u" <> " \
        \FROM upserted u \
        \JOIN station_information si \
        \  ON si.station_id = u.station_id \
        \ AND si.reported   = u.reported"
      params :: [PG.Action]
      params =
        [ PG.toField endT
        , PG.toField scanStart
        , PG.toField scanEnd
        ] <> sidParams <>
        -- empty_sec CASE
        [ PG.toField emptyThresh, PG.toField fullThresh, PG.toField endT, PG.toField startT
        , PG.toField emptyThresh, PG.toField endT, PG.toField startT
        , PG.toField startT, PG.toField endT
        -- full_sec CASE
        , PG.toField emptyThresh, PG.toField fullThresh, PG.toField endT, PG.toField startT
        , PG.toField fullThresh, PG.toField endT, PG.toField startT
        , PG.toField startT, PG.toField endT
        -- HAVING
        , PG.toField startT, PG.toField endT
        -- INSERT constants + LATERAL bound
        , PG.toField startT, PG.toField endT, PG.toField emptyThresh, PG.toField fullThresh
        , PG.toField endT
        ]
  rows <- map unStationInfoOccRow <$> PG.query conn sql params
  case mStationId of
    Nothing ->
      void $ PG.execute conn
        "INSERT INTO station_occupancy_buckets (range_start, range_end, empty_thresh, full_thresh) \
        \VALUES (?, ?, ?, ?) \
        \ON CONFLICT (range_start, range_end, empty_thresh, full_thresh) \
        \DO UPDATE SET filled_at = NOW()"
        (startT, endT, emptyThresh, fullThresh)
    Just _ -> pure ()
  pure rows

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
  let mSid :: Maybe Int32 = fromIntegral <$> stationId
      tag = T.pack $ "station=" <> show stationId
                  <> " start=" <> show startT
                  <> " end="   <> show endT
  -- Read-only lookup; no transaction.
  cached <- withDbConnection $ \conn ->
              lookupStationOccupancyPg conn emptyThresh fullThresh mSid startT endT
  case cached of
    [] -> do
      logDebug $ "[occupancy-cache] MISS " <> tag
      result <- withDbConnection $ \conn -> withTransaction conn $ do
        -- Re-check inside transaction in case another caller filled while we waited.
        cached' <- lookupStationOccupancyPg conn emptyThresh fullThresh mSid startT endT
        case cached' of
          [] -> fillStationOccupancyPg conn emptyThresh fullThresh mSid startT endT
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
  withDbConnection $ \conn -> withTransaction conn $
    void $ fillStationOccupancyPg conn emptyThresh fullThresh Nothing startBucket endBucket

queryStationOccupancyE :: (Integral a, MonadBeamInsertReturning Postgres m)
                      => Int32 -> Int32 -> Maybe a -> UTCTime -> UTCTime
                      -> m [(StationInformation, StationOccupancy)]
queryStationOccupancyE emptyThresh fullThresh stationId startT endT = do
  occLookup <- runSelectReturningList . select $ lookupStationOccupancy emptyThresh fullThresh stationId startT endT
  case occLookup of
    -- No cached data found: calculate, store, and return it.
    [] -> do
      runInsert $ cacheStationOccupancy emptyThresh fullThresh stationId startT endT
      runSelectReturningList . select $ lookupStationOccupancy emptyThresh fullThresh stationId startT endT

    -- Cached data found: return it.
    xs -> pure xs
