{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE PartialTypeSignatures #-}

-- | This module contains expressions for querying the database.

module Haskbike.Database.Expressions
     ( StationStatusVisRow
     , StationStatusVisRowT (..)
     , disabledDocksExpr
     , infoByIdE
     , infoByIdQ
     , insertStationInformationExpr
     , integrateColumns
     , queryChargingInfrastructure
     , queryChargingInfrastructureE
     , queryCurrentSystemStatusSnapshot
     , queryLatestInfo
     , queryLatestInfoBefore
     , queryLatestInfoLookup
     , queryLatestQueryLogs
     , queryLatestQueryLogsE
     , queryLatestQueryLogsNubE
     , queryLatestStatusBetweenExpr
     , queryLatestStatusLookup
     , queryLatestStatuses
     , queryLatestSystemInfoBetweenE
     , queryLatestSystemInfoE
     , queryStationBefore
     , queryStationBeforeExpr
     , queryStationIdExpr
     , queryStationIdLikeExpr
     , queryStationStatusExpr
     , querySystemStatusAtRangeExpr
     , querySystemStatusAtRangeQ
     , statusBetween
     , statusBetweenExpr
     , statusBetweenVisDedup
     , statusInfoBetweenExpr
     , sumInt32_
     , systemStatusBetweenExpr
     , timeDelta
     , winVal_
     ) where

import           Control.Arrow                               ( (&&&) )
import           Control.Lens                                hiding ( reuse, (<.) )
import           Control.Monad                               ( join )

import           Data.Containers.ListUtils
import           Data.Int                                    ( Int32, Int64 )
import qualified Data.Map                                    as Map
import           Data.Maybe                                  ( fromMaybe, listToMaybe )
import           Data.String                                 ( IsString, fromString )
import qualified Data.Text                                   as T
import qualified Data.Text                                   as Text
import           Data.Time
import           Data.Time.Extras

import           Database.Beam                               hiding ( Database )
import           Database.Beam.Backend                       ( HasSqlValueSyntax, timestampType )
import           Database.Beam.Backend.SQL                   ( BeamSqlBackend, HasSqlValueSyntax (..) )
import           Database.Beam.Backend.SQL.BeamExtensions    ( BeamHasInsertOnConflict (anyConflict, onConflictDoNothing),
                                                               insertOnConflict )
import           Database.Beam.Postgres                      ( Postgres )
import qualified Database.Beam.Postgres                      as Pg
import           Database.Beam.Postgres.Full                 hiding ( insert )
import           Database.Beam.Postgres.Syntax
import qualified Database.Beam.Query.Adhoc                   as Adhoc
import           Database.Beam.Query.CTE                     ( QAnyScope )
import           Database.Beam.Query.Internal                ( QAgg, QGenExpr (QExpr), QNested, QWindowExpr )

import           Effectful

import qualified Haskbike.API.ResponseWrapper                as AT
import qualified Haskbike.API.StationInformation             as AT
import qualified Haskbike.API.StationStatus                  as AT
import qualified Haskbike.API.SystemInformation              as AT
import           Haskbike.Database.BikeShare
import           Haskbike.Database.DaysAgo
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationLookup
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Effects.Database                   ( Database, withPostgres )
import           Haskbike.TimeInterval

import           Text.Pretty.Simple.Extras


-- | Lift a value expression into a window expression context so window
-- projections can combine current-row columns with @OVER@ expressions (e.g.
-- @col - LAG(col) OVER w@) in a single CTE pass.
winVal_ :: QExpr be s a -> QWindowExpr be s a
winVal_ (QExpr e) = QExpr e

-- | Difference between two timestamps in whole seconds:
-- @CAST(EXTRACT(EPOCH FROM (a - b)) AS INT)@.
--
-- Subtracts the two timestamps first so PostgreSQL performs a single int64
-- timestamp difference and a single @EXTRACT(EPOCH)@ instead of two
-- @numeric@-returning @EXTRACT(EPOCH)@ calls per row.
timeDelta :: (HasSqlTime t, Integral b)
          => QGenExpr ctx Postgres s t -> QGenExpr ctx Postgres s t -> QGenExpr ctx Postgres s b
timeDelta = customExpr_ (\a b -> "CAST(EXTRACT(EPOCH FROM (" <> a <> " - " <> b <> ")) AS INT)")


-- | Expression to query the all statuses for the system between two times.
systemStatusBetweenExpr :: UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s))
systemStatusBetweenExpr start_time end_time =
  do
    info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
    status <- all_ (bikeshareDb ^. bikeshareStationStatus)
    guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info &&.
            between_  (status ^. statusLastReported) (val_ start_time) (val_ end_time)
           )
    pure status

statusBetween :: Database :> es => Int -> UTCTime -> UTCTime -> Eff es [StationStatus]
statusBetween stationId startTime endTime = do
  withPostgres .
    runSelectReturningList . select $ -- limit_ 10000 $
    statusBetweenExpr (fromIntegral stationId) startTime endTime


-- | Slim 'Beamable' projection of a @station_status@ row containing only the 14
-- columns needed for single-station visualization (avoiding decoding the other 12
-- unused columns).
data StationStatusVisRowT f = StationStatusVisRow
  { _ssvrLastReported    :: C f UTCTime
  , _ssvrIsCharging      :: C f Bool
  , _ssvrBikesAvailable  :: C f Int32
  , _ssvrBikesDisabled   :: C f Int32
  , _ssvrDocksAvailable  :: C f Int32
  , _ssvrDocksDisabled   :: C f Int32
  , _ssvrAvailableBoost  :: C f Int32
  , _ssvrAvailableIconic :: C f Int32
  , _ssvrAvailableEfit   :: C f Int32
  , _ssvrAvailableEfitG5 :: C f Int32
  , _ssvrAvailableChloe  :: C f Int32
  , _ssvrAvailableCosmo  :: C f Int32
  , _ssvrAvailableAstro  :: C f Int32
  , _ssvrAvailableMetro  :: C f Int32
  } deriving (Generic, Beamable)

type StationStatusVisRow = StationStatusVisRowT Identity
deriving instance Show StationStatusVisRow
deriving instance Eq StationStatusVisRow

-- | Query deduplicated single-station status rows for visualization between
-- @[startTime, endTime]@ using Beam CTEs, @DISTINCT ON (last_reported)@, and
-- @LAG()@ / @LEAD()@ window functions.
--
-- Projects only the 14 columns rendered by @StationStatusVisualization@ and
-- performs lossless @StepAfter@ consecutive-unchanged deduplication in
-- PostgreSQL — always preserving the first row, every row where any plotted
-- count or charging flag changed, and the final row. Uses static
-- @last_reported >= ? AND last_reported <= ?@ bounds for PostgreSQL partition
-- pruning and index-ordered scans.
statusBetweenVisDedup :: Database :> es => Int -> UTCTime -> UTCTime -> Eff es [StationStatusVisRow]
statusBetweenVisDedup stationId startTime endTime =
  withPostgres $ runSelectReturningList $ selectWith $ statusBetweenVisDedupE (fromIntegral stationId) startTime endTime

statusBetweenVisDedupE :: Int32 -> UTCTime -> UTCTime
                       -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationStatusVisRowT (QGenExpr QValueContext Postgres s)))
statusBetweenVisDedupE stationId startTime endTime = do
  distinctStatus <- selecting $ do
    (_infoRep, vis) <-
      Pg.pgNubBy_ (\(_, r :: StationStatusVisRowT (QExpr Postgres QAnyScope)) -> _ssvrLastReported r) $
      orderBy_ (\(infoRep, r :: StationStatusVisRowT (QExpr Postgres (QNested QAnyScope))) -> (asc_ (_ssvrLastReported r), desc_ infoRep)) $ do
        s <- all_ (bikeshareDb ^. bikeshareStationStatus)
        guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) s ==. val_ stationId &&.
                s ^. statusLastReported >=. val_ startTime &&.
                s ^. statusLastReported <=. val_ endTime)
        pure ( (_unInformationReported . _statusInfoId . _statusCommon) s
             , mkVisRow s
             )
    pure vis

  windowed <- selecting $
    withWindow_
      (\r -> frame_ (noPartition_ @Int32) (orderPartitionBy_ (asc_ (_ssvrLastReported r))) noBounds_)
      (\r w ->
        ( r
        , lag1_  (as_ @(Maybe UTCTime) (just_ (_ssvrLastReported r))) `over_` w
        , lead1_ (as_ @(Maybe UTCTime) (just_ (_ssvrLastReported r))) `over_` w
        , prevVisRow r w
        ))
      (reuse distinctStatus)

  pure $ orderBy_ (asc_ . _ssvrLastReported) $ do
    (r, prevTs, nextTs, p) <- reuse windowed
    guard_ (   isNothing_ prevTs
           ||. isNothing_ nextTs
           ||. _ssvrIsCharging      r /=. _ssvrIsCharging      p
           ||. _ssvrBikesAvailable  r /=. _ssvrBikesAvailable  p
           ||. _ssvrBikesDisabled   r /=. _ssvrBikesDisabled   p
           ||. _ssvrDocksAvailable  r /=. _ssvrDocksAvailable  p
           ||. _ssvrDocksDisabled   r /=. _ssvrDocksDisabled   p
           ||. _ssvrAvailableBoost  r /=. _ssvrAvailableBoost  p
           ||. _ssvrAvailableIconic r /=. _ssvrAvailableIconic p
           ||. _ssvrAvailableEfit   r /=. _ssvrAvailableEfit   p
           ||. _ssvrAvailableEfitG5 r /=. _ssvrAvailableEfitG5 p
           ||. _ssvrAvailableChloe  r /=. _ssvrAvailableChloe  p
           ||. _ssvrAvailableCosmo  r /=. _ssvrAvailableCosmo  p
           ||. _ssvrAvailableAstro  r /=. _ssvrAvailableAstro  p
           ||. _ssvrAvailableMetro  r /=. _ssvrAvailableMetro  p
           )
    pure r
  where
    mkVisRow :: StationStatusT (QExpr Postgres s') -> StationStatusVisRowT (QExpr Postgres s')
    mkVisRow s =
      StationStatusVisRow
        (s ^. statusLastReported)
        (s ^. statusIsChargingStation)
        (s ^. statusNumBikesAvailable)
        (s ^. statusNumBikesDisabled)
        (s ^. statusNumDocksAvailable)
        (s ^. statusNumDocksDisabled)
        (s ^. vehicleTypesAvailableBoost)
        (s ^. vehicleTypesAvailableIconic)
        (s ^. vehicleTypesAvailableEfit)
        (s ^. vehicleTypesAvailableEfitG5)
        (s ^. vehicleTypesAvailableChloe)
        (s ^. vehicleTypesAvailableCosmo)
        (s ^. vehicleTypesAvailableAstro)
        (s ^. vehicleTypesAvailableMetro)

    prevVisRow :: StationStatusVisRowT (QExpr Postgres s')
               -> QWindow Postgres s'
               -> StationStatusVisRowT (QWindowExpr Postgres s')
    prevVisRow r w =
      StationStatusVisRow
        (winVal_ (_ssvrLastReported r))
        (lagWithDefault_ (_ssvrIsCharging      r) (val_ (1 :: Int32)) (_ssvrIsCharging      r) `over_` w)
        (lagWithDefault_ (_ssvrBikesAvailable  r) (val_ (1 :: Int32)) (_ssvrBikesAvailable  r) `over_` w)
        (lagWithDefault_ (_ssvrBikesDisabled   r) (val_ (1 :: Int32)) (_ssvrBikesDisabled   r) `over_` w)
        (lagWithDefault_ (_ssvrDocksAvailable  r) (val_ (1 :: Int32)) (_ssvrDocksAvailable  r) `over_` w)
        (lagWithDefault_ (_ssvrDocksDisabled   r) (val_ (1 :: Int32)) (_ssvrDocksDisabled   r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableBoost  r) (val_ (1 :: Int32)) (_ssvrAvailableBoost  r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableIconic r) (val_ (1 :: Int32)) (_ssvrAvailableIconic r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableEfit   r) (val_ (1 :: Int32)) (_ssvrAvailableEfit   r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableEfitG5 r) (val_ (1 :: Int32)) (_ssvrAvailableEfitG5 r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableChloe  r) (val_ (1 :: Int32)) (_ssvrAvailableChloe  r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableCosmo  r) (val_ (1 :: Int32)) (_ssvrAvailableCosmo  r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableAstro  r) (val_ (1 :: Int32)) (_ssvrAvailableAstro  r) `over_` w)
        (lagWithDefault_ (_ssvrAvailableMetro  r) (val_ (1 :: Int32)) (_ssvrAvailableMetro  r) `over_` w)


-- | Expression to query the statuses for a station between two times.
statusBetweenExpr :: Int32 -> UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s))
statusBetweenExpr stationId startTime endTime = do
  -- Never return two statuses for the same (_statusLastReported, (_unInformationStationId . _statusInfoId . _statusCommon)) - this breaks the graph rendering.
  -- This can happen if the station information changes (reported) without the status changing.
  status <- Pg.pgNubBy_ (_statusLastReported . _statusCommon &&& (_unInformationStationId . _statusInfoId . _statusCommon)) $
            orderBy_ (asc_ . _statusLastReported . _statusCommon)
            (all_ (bikeshareDb ^. bikeshareStationStatus))
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. val_ stationId &&.
          between_ (status ^. statusLastReported) (val_ startTime) (val_ endTime))
  pure status

-- | Expression to query the station information and statuse for a station between two times.
statusInfoBetweenExpr :: Int32 -> UTCTime -> UTCTime
                      -> Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationStatusT (QGenExpr QValueContext Postgres s))
statusInfoBetweenExpr stationId startTime endTime = do
  -- Never return two statuses for the same (_statusLastReported, (_unInformationStationId . _statusInfoId . _statusCommon)) - this breaks the graph rendering.
  -- This can happen if the station information changes (reported) without the status changing.
  status <- Pg.pgNubBy_ (_statusLastReported . _statusCommon &&& (_unInformationStationId . _statusInfoId . _statusCommon)) $
            orderBy_ (asc_ . _statusLastReported . _statusCommon)
            (all_ (bikeshareDb ^. bikeshareStationStatus))
  info   <- lateral_ status $ \status' -> do
            nub_ $ related_ (bikeshareDb ^. bikeshareStationInformation) ((_statusInfoId . _statusCommon) status')
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. val_ stationId &&.
          between_ (status ^. statusLastReported) (val_ startTime) (val_ endTime))
  pure (info, status)


infoByIdQ :: Database :> es => Int -> Eff es [StationInformation]
infoByIdQ stationId = withPostgres . runSelectReturningList . selectWith $ infoByIdE [fromIntegral stationId]

-- | Expression to query information for stations by their IDs.
-- Joins @station_lookup@ directly to @station_information@ by primary key without touching @station_status@.
infoByIdE :: [Int32] -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
infoByIdE stationIds = do
  info         <- selecting $ all_ (bikeshareDb ^. bikeshareStationInformation)
  statusLookup <- selecting $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    info' <- reuse info
    statusLookup' <- reuse statusLookup
    guard_' ((_unStatusStationId . _stnLookup) statusLookup' `references_'` info')
    guard_ (_infoStationId info' `in_` map val_ stationIds)
    pure info'

-- | Insert station information into the database.
insertStationInformationExpr :: [(UTCTime, AT.StationInformation)] -> SqlInsert Postgres StationInformationT
insertStationInformationExpr stations =
  insert (bikeshareDb ^. bikeshareStationInformation)
  (insertExpressions (map (uncurry fromJSONToBeamStationInformation) stations))
  -- (conflictingFields primaryKey) (onConflictUpdateInstead (\i -> ( _infoName                    i
  --                                                                , _infoPhysicalConfiguration   i
  --                                                                , _infoCapacity                i
  --                                                                , _infoIsChargingStation       i
  --                                                                , _infoIsValetStation          i
  --                                                                , _infoIsVirtualStation        i
  --                                                                , _infoActive                  i
  --                                                                )
  --                                                         ))

disabledDocksExpr :: Q Postgres BikeshareDb s (QGenExpr QValueContext Postgres s Text.Text, QGenExpr QValueContext Postgres s Int32)
disabledDocksExpr = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status <- all_ (bikeshareDb ^. bikeshareStationStatus)
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info &&. status ^. statusNumDocksDisabled >. 0)
  pure ( info   ^. infoName
       , status ^. statusNumDocksDisabled
       )

queryStationStatusExpr :: Maybe Integer -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s), StationStatusT (QGenExpr QValueContext Postgres s))
queryStationStatusExpr limit = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status <- case limit of
    Just limit' -> limit_ limit' $ all_ (bikeshareDb ^. bikeshareStationStatus)
    Nothing     ->                 all_ (bikeshareDb ^. bikeshareStationStatus)
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info)
  pure (info, status)

queryStationIdExpr :: String -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s))
queryStationIdExpr station_name = do
  info <- all_ (bikeshareDb ^. bikeshareStationInformation)
  guard_ (_infoName info ==. val_ (Text.pack station_name))
  pure info

queryStationIdLikeExpr :: String -> Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s))
queryStationIdLikeExpr station_name = do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  guard_ (_infoName info `like_` val_ (Text.pack station_name))
  pure info


-- | Expression to query the latest statuses not later than a given time for each station.
queryLatestStatusBetweenExpr :: UTCTime -> UTCTime -> Q Postgres BikeshareDb s (StationStatusT (QExpr Postgres s))
queryLatestStatusBetweenExpr earliestTime latestTime = do
  (stationId, maxTime) <-
    aggregate_ (\s -> ( group_ ((_unInformationStationId . _statusInfoId . _statusCommon)    s)
                      , max_   (s ^. statusLastReported)
                      )
               ) $
    filter_ (\ss -> between_ (ss ^. statusLastReported) (val_ earliestTime) (val_ latestTime)) $
    all_ (bikeshareDb ^. bikeshareStationStatus)

  join_'
    (bikeshareDb ^. bikeshareStationStatus)
    (\status ->
       sqlBool_ (between_ (status ^. statusLastReported) (val_ earliestTime) (val_ latestTime)) &&?.
       (stationId ==?. (_unInformationStationId . _statusInfoId . _statusCommon) status            ) &&?.
       (maxTime ==?. just_ (status ^. statusLastReported))
    )


-- | Query the latest status (within 24 hours prior to @latestTime@) and its matching
-- @station_information@ for every station in @station_lookup@.
--
-- Uses static @last_reported@ bounds for PostgreSQL partition pruning and @CROSS JOIN LATERAL@
-- with @ORDER BY last_reported DESC, info_reported DESC LIMIT 1@ so each station does a single
-- backward index probe.
queryStationBefore :: Database :> es => UTCTime -> Eff es [(StationInformation, StationStatus)]
queryStationBefore latestTime =
  withPostgres $ runSelectReturningList $ select $ queryStationBeforeExpr latestTime

-- | Expression to query the latest statuses not later than a given time for each station.
queryStationBeforeExpr :: UTCTime
                       -> Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s), StationStatusT (QExpr Postgres s))
queryStationBeforeExpr latestTime = do
  let earliestTime = addUTCTime (-60 * 60 * 24) latestTime
  sl <- all_ (bikeshareDb ^. bikeshareStationLookup)
  s  <- lateral_ sl $ \sl' ->
    limit_ 1 $
    orderBy_ (\ss -> (desc_ (ss ^. statusLastReported), desc_ ((_unInformationReported . _statusInfoId . _statusCommon) ss))) $ do
      ss <- all_ (bikeshareDb ^. bikeshareStationStatus)
      guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) ss ==. (_unInformationStationId . _unStatusStationId . _stnLookup) sl' &&.
              ss ^. statusLastReported >=. val_ earliestTime &&.
              ss ^. statusLastReported <=. val_ latestTime)
      pure ss
  info <- join_' (bikeshareDb ^. bikeshareStationInformation) (\inf ->
            (_statusInfoId . _statusCommon) s `references_'` inf)
  pure (info, s)

mkTime :: UTCTime -> QGenExpr ctxt Postgres s b
mkTime  = (`cast_` (DataType $ timestampType Nothing True)) . val_

-- | Helper for @CAST(COALESCE(SUM(x), 0) AS INT)@ returning @Int32@.
sumInt32_ :: QExpr Postgres s Int32 -> QAgg Postgres s Int32
sumInt32_ x = cast_ (fromMaybe_ (val_ (0 :: Int32)) (sum_ x)) int

sumVehicleTypes_ :: VehicleTypeMixin (QExpr Postgres s) -> VehicleTypeMixin (QAgg Postgres s)
sumVehicleTypes_ vta =
  VehicleTypeMixin
    (sumInt32_ (_availableBoost          vta))
    (sumInt32_ (_availableIconic         vta))
    (sumInt32_ (_availableEfit           vta))
    (sumInt32_ (_availableEfitG5         vta))
    (sumInt32_ (_availableChloe          vta))
    (sumInt32_ (_availableCosmo          vta))
    (sumInt32_ (_availableAstro          vta))
    (sumInt32_ (_availableMetro          vta))
    (sumInt32_ (_availableMetroBase      vta))
    (sumInt32_ (_availableMetroConnected vta))
    (sumInt32_ (_availableTrailer        vta))

-- | Query a single latest system-wide status snapshot using @station_lookup@ and
-- static partition-pruned exact-key lookups into @station_status@.
queryCurrentSystemStatusSnapshot :: Database :> es
                                 => Eff es (Maybe (UTCTime, Int32, Int32, Int32, Int32, VehicleTypeCounts))
queryCurrentSystemStatusSnapshot = withPostgres $ do
  mMaxT <- runSelectReturningOne $ select $
    aggregate_ (\sl -> max_ ((_unStatusLastReported . _stnLookup) sl)) $
    all_ (bikeshareDb ^. bikeshareStationLookup)
  case join mMaxT of
    Just maxT -> do
      let minT = addUTCTime (-60 * 60 * 24) maxT
      mRow <- runSelectReturningOne $ select $
        aggregate_ (\s ->
          ( max_ (s ^. statusLastReported)
          , sumInt32_ (s ^. statusNumBikesAvailable)
          , sumInt32_ (s ^. statusNumBikesDisabled)
          , sumInt32_ (s ^. statusNumDocksAvailable)
          , sumInt32_ (s ^. statusNumDocksDisabled)
          , sumVehicleTypes_ (_statusVehicleTypesAvailable s)
          )) $ do
          sl <- all_ (bikeshareDb ^. bikeshareStationLookup)
          guard_ ((_unStatusLastReported . _stnLookup) sl >=. val_ minT &&.
                  (_unStatusLastReported . _stnLookup) sl <=. val_ maxT)
          join_' (bikeshareDb ^. bikeshareStationStatus) (\s ->
            sqlBool_ (s ^. statusLastReported >=. val_ minT &&.
                      s ^. statusLastReported <=. val_ maxT) &&?.
            (_stnLookup sl `references_'` s))
      pure $ case mRow of
        Just (Just t, ba, bd, da, dd, vta) -> Just (t, ba, bd, da, dd, vta)
        _                                  -> Nothing
    Nothing -> pure Nothing

-- | Returns one row per time interval with system-wide summed availability across all stations.
--
-- Uses static partition-pruning @last_reported@ bounds over @[minStart, maxEnd)@ and
-- @CROSS JOIN LATERAL (... ORDER BY last_reported DESC LIMIT 1)@ driven by @station_lookup@.
querySystemStatusAtRangeQ :: Database :> es
                          => UTCTime -> UTCTime -> Integer
                          -> Eff es [( UTCTime
                                     , Int32, Int32, Int32, Int32
                                     , VehicleTypeCounts
                                     )]
querySystemStatusAtRangeQ start end increment =
  case generateTimeRange start end (fromIntegral increment) of
    [] -> pure []
    ends -> do
      let starts   = map (addUTCTime (-60 * fromIntegral increment)) ends
          minStart = minimum starts
          maxEnd   = maximum ends
          pairs    = zipWith (\s e -> (mkTime s, mkTime e)) starts ends
      withPostgres $ runSelectReturningList $ select $
        orderBy_ (\row -> asc_ (row ^. _1)) $
        aggregate_ (\(iEnd, (ba, bd, da, dd, vta)) ->
          ( group_ iEnd
          , sumInt32_ ba
          , sumInt32_ bd
          , sumInt32_ da
          , sumInt32_ dd
          , sumVehicleTypes_ vta
          )) $ do
          (iStart, iEnd) <- values_ pairs
          sl <- all_ (bikeshareDb ^. bikeshareStationLookup)
          (_ts, counts) <- lateral_ (iStart, iEnd, (_unInformationStationId . _unStatusStationId . _stnLookup) sl) $ \(iStart', iEnd', slSid) ->
            limit_ 1 $
            orderBy_ (\(ts, _) -> desc_ ts) $ do
              ss <- all_ (bikeshareDb ^. bikeshareStationStatus)
              guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) ss ==. slSid &&.
                      ss ^. statusLastReported >=. val_ minStart &&.
                      ss ^. statusLastReported <.  val_ maxEnd   &&.
                      ss ^. statusLastReported >=. iStart'       &&.
                      ss ^. statusLastReported <.  iEnd')
              pure ( ss ^. statusLastReported
                   , ( ss ^. statusNumBikesAvailable
                     , ss ^. statusNumBikesDisabled
                     , ss ^. statusNumDocksAvailable
                     , ss ^. statusNumDocksDisabled
                     , _statusVehicleTypesAvailable ss
                     )
                   )
          pure (iEnd, counts)

{- Expression to query aggregate information from the latest statuses not later than a given time for each station.

>>> (runPgDebug "haskbike" . runSelectReturningList . selectWith) $
      querySystemStatusAtRangeExpr
      (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 00 00)))
      (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 45 00)))
      (minsPerHourlyInterval 4) -- 15 minutes
[ (2023-10-27 06:00:00 UTC, Just 5998, Just 301, Just 7216, Just 69, Just 5742, Just 70, Just 186)
, (2023-10-27 06:15:00 UTC, Just 5991, Just 304, Just 7221, Just 69, Just 5731, Just 70, Just 190)
, (2023-10-27 06:30:00 UTC, Just 6004, Just 296, Just 7192, Just 70, Just 5739, Just 70, Just 195)
, (2023-10-27 06:45:00 UTC, Just 6023, Just 285, Just 7186, Just 68, Just 5755, Just 73, Just 195)
]
-}
querySystemStatusAtRangeExpr :: UTCTime -> UTCTime -> Integer -> With Postgres BikeshareDb (Q Postgres
                    BikeshareDb
                    s
                    (QGenExpr QValueContext Postgres s UTCTime,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     QGenExpr QValueContext Postgres s Int32,
                     ( ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     , ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     , ( QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       , QGenExpr QValueContext Postgres s Int32
                       )
                     )))
querySystemStatusAtRangeExpr earliestTime latestTime interval = do
  let rangeEnds = generateTimeRange earliestTime latestTime (fromIntegral interval)
      minStart  = addUTCTime (-60 * fromIntegral interval) earliestTime
  timeIntervals <- selecting $
    values_ $ map (\t -> (mkTime (addUTCTime (-60 * fromIntegral interval) t), mkTime t)) rangeEnds

  pure $ aggregate_ (\(i, s) -> ( group_ i
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumBikesAvailable)))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumBikesDisabled )))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumDocksAvailable)))
                                , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. statusNumDocksDisabled )))
                                , ( ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableBoost         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableIconic        )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableEfit          )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableEfitG5        )))
                                    )
                                  , ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableChloe         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableCosmo         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableAstro         )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetro         )))
                                    )
                                  , ( as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetroBase     )))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableMetroConnected)))
                                    , as_ @Int32 (fromMaybe_ 0 (sumOver_ allInGroup_ (s ^. vehicleTypesAvailableTrailer       )))
                                    )
                                  )
                                ) ) $ do
    intervals' <- reuse timeIntervals
    latestStatusKeys <-
      aggregate_ (\(i, s) -> ( group_ (snd i)
                             , group_ ((_unInformationStationId . _statusInfoId . _statusCommon) s)
                             , maxOver_ distinctInGroup_ (s ^. statusLastReported) `filterWhere_` uncurry (between_ (s ^. statusLastReported)) i
                             )
                 ) $ do
      intervals <- reuse timeIntervals
      statuses' <- join_ (bikeshareDb ^. bikeshareStationStatus)
                (\status -> (status ^. statusLastReported) >=. val_ minStart &&.
                            (status ^. statusLastReported) <.  val_ latestTime &&.
                            (status ^. statusLastReported) >=. fst intervals &&.
                            (status ^. statusLastReported) <.  snd intervals)
      guard_ (uncurry (between_ (statuses' ^. statusLastReported)) intervals)
      pure (intervals, statuses')

    latestStatuses <- join_' (bikeshareDb ^. bikeshareStationStatus)
                      (\status -> sqlBool_ ((status ^. statusLastReported) >=. val_ minStart &&. (status ^. statusLastReported) <. val_ latestTime) &&?.
                                  (_unInformationStationId . _statusInfoId . _statusCommon) status ==?. (latestStatusKeys ^. _2) &&?.
                                  just_ (status ^. statusLastReported) ==?. (latestStatusKeys ^. _3))
    intervals <- reuse timeIntervals

    guard_ (latestStatusKeys ^. _1 ==. snd intervals' &&.
            (_unInformationStationId . _statusInfoId . _statusCommon) latestStatuses ==. latestStatusKeys ^. _2 &&.
            uncurry (between_ (latestStatuses ^. statusLastReported)) intervals)
    pure (snd intervals, latestStatuses)


-- * Integrals of fields.

-- Run with:
--   withPostgres $ runSelectReturningList $ selectWith $ integrateColumns (StatusVariationQuery (Just (7001)) [EarliestTime (UTCTime (fromGregorian 2023 11 18) (timeOfDayToTime midnight)), LatestTime (UTCTime (fromGregorian 2023 11 19) (timeOfDayToTime midnight))])
-- | Helper for @CAST(COALESCE(SUM(x), 0) AS BIGINT)@ returning @Int64@.
sumInt64_ :: QExpr Postgres s Int64 -> QAgg Postgres s Int64
sumInt64_ x = cast_ (fromMaybe_ (val_ (0 :: Int64)) (sum_ x)) bigint

-- | Query time-weighted availability integrals per station using a single-pass CTE
-- that computes @dt@ once per row and joins active @station_information@ rows via
-- the partial @WHERE active = true@ index.
integrateColumns :: be ~ Postgres
                 => StatusVariationQuery
                 -> With
                      be
                      BikeshareDb
                      (Q be BikeshareDb s
                        ( QGenExpr QValueContext be s Int32
                        , QGenExpr QValueContext be s Bool    -- ^ Charging station
                        , QGenExpr QValueContext be s Int32   -- ^ Station capacity
                        , QGenExpr QValueContext be s Int64   -- ^ Total seconds
                        , ( QGenExpr QValueContext be s Int64 -- ^ Integral of number of bikes available
                          , QGenExpr QValueContext be s Int64 -- ^ Integral of number of bikes disabled
                          , QGenExpr QValueContext be s Int64 -- ^ Integral of number of docks available
                          , QGenExpr QValueContext be s Int64 -- ^ Integral of number of docks disabled
                          )
                        , ( ( QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            )
                          , ( QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            )
                          , ( QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            , QGenExpr QValueContext be s Int64
                            )
                          )
                        )
                      )
integrateColumns variation = do
  lagged <- selecting $
    withWindow_
      (\row -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) row))
                      (orderPartitionBy_ ( (asc_ . _statusLastReported . _statusCommon) row
                                         , (asc_ . _unInformationReported . _statusInfoId . _statusCommon) row
                                         ))
                      noBounds_)
      (\row w ->
        let prevTs = lagWithDefault_ (row ^. statusLastReported) (val_ (1 :: Int32)) (row ^. statusLastReported) `over_` w
            dt     = as_ @Int32 (timeDelta (winVal_ (row ^. statusLastReported)) prevTs)
        in ( (_unInformationStationId . _statusInfoId . _statusCommon) row
           , dt
           , ( row ^. statusNumBikesAvailable
             , row ^. statusNumBikesDisabled
             , row ^. statusNumDocksAvailable
             , row ^. statusNumDocksDisabled
             )
           , _statusVehicleTypesAvailable row
           ))
      (filter_ (filterFor_ variation) (all_ (bikeshareDb ^. bikeshareStationStatus)))

  agg <- selecting $
    aggregate_ (\(stationId, dt, (ba, bd, da, dd), vta) ->
      let dt64 = cast_ dt bigint
          wsum x = sumInt64_ (cast_ x bigint * dt64)
      in ( group_ stationId
         , cast_ (fromMaybe_ (val_ (0 :: Int32)) (sum_ dt)) bigint
         , ( wsum ba
           , wsum bd
           , wsum da
           , wsum dd
           )
         , ( ( wsum (_availableBoost          vta)
             , wsum (_availableIconic         vta)
             , wsum (_availableEfit           vta)
             , wsum (_availableEfitG5         vta)
             )
           , ( wsum (_availableChloe          vta)
             , wsum (_availableCosmo          vta)
             , wsum (_availableAstro          vta)
             , wsum (_availableMetro          vta)
             )
           , ( wsum (_availableMetroBase      vta)
             , wsum (_availableMetroConnected vta)
             , wsum (_availableTrailer        vta)
             )
           )
         ))
      (reuse lagged)

  pure $ do
    (sId, totalSec, mainInts, vehInts) <- reuse agg
    info <- join_ (bikeshareDb ^. bikeshareStationInformation)
                  (\inf -> _infoStationId inf ==. sId &&. _infoActive inf ==. val_ True)
    pure ( sId
         , info ^. infoIsChargingStation
         , info ^. infoCapacity
         , totalSec
         , mainInts
         , vehInts
         )

-- | Get the latest status records for each station.
-- queryLatestStatuses :: be ~ Postgres
--                     => With be BikeshareDb
--                     (Q be BikeshareDb s (StationInformationT (QExpr be s), StationStatusT (QGenExpr QValueContext be s)))
queryLatestStatuses :: Q Postgres BikeshareDb s (StationInformationT (QExpr Postgres s), StationStatusT (QExpr Postgres s))
queryLatestStatuses = do
  info    <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status  <- filter_ (\s -> s ^. statusLastReported >=. (daysAgo_ . val_ . DaysAgo) (1 :: Int32)
                        &&. s ^. statusLastReported <=. (daysAgo_ . val_ . DaysAgo) (-1 :: Int32)) $
             all_ (bikeshareDb ^. bikeshareStationStatus)
  station <- all_ (bikeshareDb ^. bikeshareStationLookup)

  guard_' ( _stnLookup station                       `references_'` status &&?.
           (_unStatusStationId . _stnLookup) station `references_'` info
          )
  pure (info, status)

-- Keep the final unchanged row so server step-after marks hold the value to the window end.
systemInfoChangePointsE :: Maybe (UTCTime, UTCTime)
                        -> With Postgres BikeshareDb
                           (Q Postgres BikeshareDb s (SystemInformationCountT (QGenExpr QValueContext Postgres s)))
systemInfoChangePointsE bounds = do
  base <- selecting $
    maybe id
      (\(startT, endT) ->
         filter_ (\cnt -> between_ (_sysInfKeyReported (_sysInfCntKey cnt))
                                 (val_ startT) (val_ endT)))
      bounds
      (all_ (bikeshareDb ^. bikeshareSystemInformationCount))

  windowed <- selecting $
    withWindow_
      (\r -> frame_ (noPartition_ @Int32)
                    (orderPartitionBy_ ( asc_ (_sysInfKeyReported (_sysInfCntKey r))
                                       , asc_ (_sysInfKeyId (_sysInfCntKey r))
                                       ))
                    noBounds_)
      (\r w ->
        ( r
        , lag1_  (as_ @(Maybe UTCTime) (just_ (_sysInfKeyReported (_sysInfCntKey r)))) `over_` w
        , lead1_ (as_ @(Maybe UTCTime) (just_ (_sysInfKeyReported (_sysInfCntKey r)))) `over_` w
        , ( lagWithDefault_ (_sysInfCntStationCount r)    (val_ (1 :: Int32)) (_sysInfCntStationCount r)    `over_` w
          , lagWithDefault_ (_sysInfCntMechanicalCount r) (val_ (1 :: Int32)) (_sysInfCntMechanicalCount r) `over_` w
          , lagWithDefault_ (_sysInfCntEbikeCount r)      (val_ (1 :: Int32)) (_sysInfCntEbikeCount r)      `over_` w
          )
        ))
      (reuse base)

  pure $
    orderBy_ (\r -> ( asc_ (_sysInfKeyReported (_sysInfCntKey r))
                    , asc_ (_sysInfKeyId (_sysInfCntKey r))
                    )) $ do
      (r, prevTs, nextTs, (prevSt, prevMe, prevEb)) <- reuse windowed
      guard_ (   isNothing_ prevTs
             ||. isNothing_ nextTs
             ||. _sysInfCntStationCount r    /=. prevSt
             ||. _sysInfCntMechanicalCount r /=. prevMe
             ||. _sysInfCntEbikeCount r      /=. prevEb)
      pure r

queryLatestSystemInfoE :: be ~ Postgres
                       => With be BikeshareDb
                       (Q be BikeshareDb s (SystemInformationCountT (QGenExpr QValueContext Postgres s)))
queryLatestSystemInfoE = systemInfoChangePointsE Nothing

queryLatestSystemInfoBetweenE :: be ~ Postgres
                              => UTCTime -> UTCTime
                              -> With be BikeshareDb
                              (Q be BikeshareDb s (SystemInformationCountT (QGenExpr QValueContext Postgres s)))
queryLatestSystemInfoBetweenE startT endT = systemInfoChangePointsE (Just (startT, endT))

-- | Get the latest query logs for each endpoint.
queryLatestQueryLogs :: Database :> es => Eff es [QueryLog]
queryLatestQueryLogs = withPostgres . runSelectReturningList $ select $ queryLatestQueryLogsE


queryLatestQueryLogsE :: Q Postgres BikeshareDb s (QueryLogT (QGenExpr QValueContext Postgres s))
queryLatestQueryLogsE =
  -- TODO: could consider using Template Haskell here, but I'm not that fancy.
  let
    -- Query latest for each endpoint.
    latestVersions           = latestQueryForEP VersionsEP
    latestVehicleTypes       = latestQueryForEP VehicleTypesEP
    latestStationInfo        = latestQueryForEP StationInformationEP
    latestStationStatus      = latestQueryForEP StationStatusEP
    latestSystemRegions      = latestQueryForEP SystemRegionsEP
    latestSystemInfo         = latestQueryForEP SystemInformationEP
    latestSystemPricingPlans = latestQueryForEP SystemPricingPlansEP
  in
    -- Union all latest queries. This allows the index to do the heavy lifting (~100ms query) versus doing a full table scan (>10s).
    latestVersions      `unionAll_`
    latestVehicleTypes  `unionAll_`
    latestStationInfo   `unionAll_`
    latestStationStatus `unionAll_`
    latestSystemRegions `unionAll_`
    latestSystemInfo    `unionAll_`
    latestSystemPricingPlans
  where
    latestQueryForEP ep =
        limit_ 1 $                                                          -- Only return 1 row per endpoint.
        filter_ (\q -> _queryLogEndpoint q ==. val_ ep) $                   -- Filter by given endpoint.
        orderBy_ (\q -> (desc_ (_queryLogTime q), desc_ (_queryLogId q))) $ -- Order by time and ID.
        all_ (bikeshareDb ^. bikeshareQueryLog)


-- | Expression to get the latest query logs for each endpoint. Variant of 'queryLatestQueryLogsE' that uses 'Pg.pgNubBy_' (instead of a CTE with 'rank_').
queryLatestQueryLogsNubE :: Q Postgres BikeshareDb s (QueryLogT (QGenExpr QValueContext Postgres s))
queryLatestQueryLogsNubE =
  Pg.pgNubBy_ _queryLogEndpoint $
  orderBy_ (asc_ . _queryLogEndpoint) $
  all_ (bikeshareDb ^. bikeshareQueryLog)


-- | Get the latest query logs for each endpoint.
queryLatestInfo :: be ~ Postgres
                      => With be BikeshareDb
                      (Q be BikeshareDb s
                       (StationInformationT (QExpr be s)))
queryLatestInfo = do
  ranked <- selecting $ do
    withWindow_ (\row -> frame_ (partitionBy_ (_infoStationId row)) (orderPartitionBy_ (desc_ (_infoReported row), desc_ (_infoId row))) noBounds_)
                (\row w -> ( row
                           , rank_ `over_` w
                           )
                ) (all_ (bikeshareDb ^. bikeshareStationInformation))
  pure $ do
    partitioned <- reuse ranked
    guard_ (partitioned ^. _2 ==. 1) -- Is max rank (latest record in partition)
    pure (partitioned ^. _1)

queryLatestInfoBefore :: (be ~ Postgres, ctx ~ QValueContext, db ~ BikeshareDb, expr ~ QGenExpr)
                      => UTCTime
                      -> With be db (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
queryLatestInfoBefore t = do
  ranked <- selecting $ do
    withWindow_ (\row -> frame_ (partitionBy_ (_infoStationId row)) (orderPartitionBy_ (desc_ (_infoReported row), desc_ (_infoId row))) noBounds_)
                (\row w -> ( row
                           , rank_ `over_` w
                           )
                ) $
      filter_' (\inf -> sqlBool_ (_infoReported inf  <=. val_ t)
               ) (all_ (bikeshareDb ^. bikeshareStationInformation))
  pure $ do
    info <- filter_ (\inf -> inf ^. _2 ==. val_ 1) (reuse ranked)
    pure (info ^. _1)

queryLatestStatusLookup :: Maybe DaysAgo -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationStatusT (QGenExpr QValueContext Postgres s)))
queryLatestStatusLookup days = do
  status <- selecting $ maybeFilterDaysAgo statusLastReported days $ all_ (bikeshareDb ^. bikeshareStationStatus)
  statusLookup <- selecting $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    status' <- reuse status
    statusLookup' <- reuse statusLookup
    guard_' (_stnLookup statusLookup' `references_'` status')
    pure status'

queryLatestInfoLookup :: Maybe DaysAgo -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (StationInformationT (QGenExpr QValueContext Postgres s)))
queryLatestInfoLookup days = do
  info    <- selecting $ all_ (bikeshareDb ^. bikeshareStationInformation)
  station <- selecting $ maybeFilterDaysAgo (to (_unStatusLastReported . _stnLookup)) days $ all_ (bikeshareDb ^. bikeshareStationLookup)
  pure $ do
    info' <- reuse info
    station' <- reuse station
    guard_' ((_unStatusStationId . _stnLookup) station' `references_'` info')
    pure info'

-- | If 'days' is Nothing, don't filter. Otherwise, filter such that 'reportedField' is within
-- @[NOW() - days, NOW() + 1 day]@ so PostgreSQL prunes both historical and future partitions.
maybeFilterDaysAgo :: Getting (QGenExpr QValueContext Postgres s1 UTCTime) s2 (QGenExpr QValueContext Postgres s1 UTCTime) -> Maybe DaysAgo -> Q Postgres db s1 s2 -> Q Postgres db s1 s2
maybeFilterDaysAgo reportedField (Just days) =
  filter_ (\s -> s ^. reportedField >=. (daysAgo_ . val_) days
             &&. s ^. reportedField <=. (daysAgo_ . val_ . DaysAgo) (-1 :: Int32))
maybeFilterDaysAgo _ Nothing                 = id

-- | Query charging infrastructure at given time.
--
-- Uses a recursive-CTE loose index scan over distinct @station_id@ values in @station_information@
-- combined with @CROSS JOIN LATERAL (... ORDER BY reported DESC, id DESC LIMIT 1)@ and an outer
-- @WHERE si.is_charging_station = true@ filter. This avoids scanning 5.65M inactive history rows,
-- works even when @station_lookup@ is empty, and accurately excludes stations that were later
-- converted away from charging.
queryChargingInfrastructure :: Database :> es
                            => UTCTime
                            -> Eff es (Maybe (Int32, Int32))
queryChargingInfrastructure atTime =
  withPostgres $ runSelectReturningOne $ selectWith $ queryChargingInfrastructureE atTime

-- | Expression to query charging infrastructure at given time.
queryChargingInfrastructureE :: (be ~ Postgres, ctx ~ QValueContext, db ~ BikeshareDb, expr ~ QGenExpr)
                             => UTCTime
                             -> With be db (Q be db s (expr ctx be s Int32, expr ctx be s Int32))
                             -- ^ (Maybe) a tuple of (number of charging stations, number of charging docks)
queryChargingInfrastructureE t = do
  sids <- selectingRecursive $ \sids ->
    (limit_ 1 $
     orderBy_ asc_ $
     fmap _infoStationId (all_ (bikeshareDb ^. bikeshareStationInformation)))
    `unionAll_`
    (do
      prevSid <- reuse sids
      lateral_ prevSid $ \prevSid' ->
        limit_ 1 $
        orderBy_ asc_ $ do
          si2 <- all_ (bikeshareDb ^. bikeshareStationInformation)
          guard_ (_infoStationId si2 >. prevSid')
          pure (_infoStationId si2))
  pure $
    aggregate_ (\(_isChg, cap) ->
      ( as_ @Int32 countAll_
      , sumInt32_ cap
      )) $ do
      sid <- reuse sids
      si  <- lateral_ sid $ \sid' ->
        limit_ 1 $
        orderBy_ (\(_, _, rep, rowId) -> (desc_ rep, desc_ rowId)) $ do
          info <- all_ (bikeshareDb ^. bikeshareStationInformation)
          guard_ (_infoStationId info ==. sid' &&. _infoReported info <=. val_ t)
          pure (_infoIsChargingStation info, _infoCapacity info, _infoReported info, _infoId info)
      guard_ (si ^. _1 ==. val_ True)
      pure (si ^. _1, si ^. _2)
