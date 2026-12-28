{-# LANGUAGE AllowAmbiguousTypes       #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE OverloadedStrings         #-}
{-# LANGUAGE PartialTypeSignatures     #-}
{-# LANGUAGE Rank2Types                #-}
{-# LANGUAGE TypeApplications          #-}

-- Signatures of beam-related functions are incredibly verbose, so let's settle for partial type signatures.
-- Sometimes it is straight up impossible to write the types down because of ambiguous types.
{-# OPTIONS_GHC -fno-warn-partial-type-signatures -fno-warn-missing-signatures #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | This module contains the operations that can be performed on the database.

module Haskbike.Database.Operations
     ( module Haskbike.Database.Operations.Dockings
     , module Haskbike.Database.Operations.StatusChanges
     , insertStationInformation
     , insertStationInformation'
     , insertStationInformation'Pg
     , insertStationInformationHistoric
     , insertStationInformationHistoricPg
     , insertStationStatus
     , insertStationStatusAsOf
     , insertStationStatusAsOfPg
     , insertStationStatusPg
     , insertSystemInformation
     , insertSystemInformationIdempotentPg
     , insertSystemInformationPg
     , lockTableAndSleep
     , queryCurrentSystemStatusSnapshot
     , queryRowCount
     , queryStationId
     , queryStationIdLike
     , queryStationInformation
     , queryStationInformationByIds
     , queryStationName
     , queryStationStatus
     , queryStationStatusBetween
     , queryStationStatusFields
     , queryStationStatusLatest
     , querySystemStatusAtRange
     , queryTableNonEmpty
     , queryTableNonEmptyPg
     , queryTableSize
     , sleepDatabaseFor
     ) where

import           Control.Lens                                hiding ( reuse, (<.) )

import           Data.Int                                    ( Int32 )
import qualified Data.IntMap.Strict                          as IntMap
import           Data.List                                   ( partition )
import qualified Data.Map                                    as Map
import           Data.Maybe                                  ( catMaybes, fromMaybe, isJust, mapMaybe )
import qualified Data.Text                                   as Text
import           Data.Time

import           Database.Beam                               hiding ( Database )
import qualified Database.Beam                               as Beam
import           Database.Beam.Backend.SQL.BeamExtensions
import           Database.Beam.Postgres
import           Database.PostgreSQL.Simple                  ( Only (..), execute_, query_ )
import qualified Database.PostgreSQL.Simple                  as PG
import           Database.PostgreSQL.Simple.Transaction      ( withTransaction )
import qualified Database.PostgreSQL.Simple.Types            as PG

import           Effectful

import           GHC.Exts                                    ( fromString )
import           GHC.Int                                     ( Int64 )

import qualified Haskbike.API.StationInformation             as AT
import qualified Haskbike.API.StationStatus                  as AT
import qualified Haskbike.API.SystemInformation              as AT
import           Haskbike.Database.BikeShare
import           Haskbike.Database.Expressions
import           Haskbike.Database.Operations.Dockings
import           Haskbike.Database.Operations.StatusChanges
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationLookup
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Effects.Database                   ( Database, withDbConnection, withPostgres,
                                                               withPostgresTransaction )


-- | Query database for station status.
queryStationStatus :: Database :> es
                   => Maybe Integer                                -- ^ Limit number of rows returned.
                   -> Eff es [(StationInformation, StationStatus)] -- ^ List of tuples of (station information, station status).
queryStationStatus limit =
  withPostgres $ runSelectReturningList $ select $
  queryStationStatusExpr limit

queryStationStatusFields =
  withPostgres $ runSelectReturningList $ select $ do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  status <- all_ (bikeshareDb ^. bikeshareStationStatus)
  guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) status ==. _infoStationId info)
  pure ( info   ^. infoName
       , status ^. statusNumBikesAvailable
       , status ^. statusNumBikesDisabled
       , status ^. statusNumDocksAvailable
       , status ^. statusNumDocksDisabled
       )


{- | Query database for all station information. -}
queryStationInformation :: Database :> es => Eff es [StationInformation] -- ^ List of station information.
queryStationInformation =
  withPostgres $ runSelectReturningList $ select $ all_ (bikeshareDb ^. bikeshareStationInformation)

{- | Query database for station information corresponding to a list of station IDs. -}
queryStationInformationByIds :: Database :> es
                             => [Int]                       -- ^ List of station IDs to query.
                             -> Eff es [StationInformation] -- ^ List of station information.
queryStationInformationByIds ids =
  withPostgres $ runSelectReturningList $ select $ do
  info   <- all_ (bikeshareDb ^. bikeshareStationInformation)
  guard_ (_infoStationId info `in_` ids')
  pure info
  where
    ids' = fromIntegral <$> ids

-- | Insert new station information into the database.
insertStationInformation :: Database :> es
                         => [(UTCTime, AT.StationInformation)]         -- ^ List of 'StationInformation' from the API response.
                         -> Eff es [StationInformationT Identity] -- ^ List of 'StationInformation' that where inserted.
insertStationInformation stations = do
  (_, _, inserted) <- insertStationInformation' stations
  pure inserted

insertStationInformation' :: Database :> es
                          => [(UTCTime, AT.StationInformation)]
                          -- ^ List of 'StationInformation' from the API response.
                          -> Eff es ([StationInformation], [StationInformation], [StationInformation])
                          -- ^ List of 'StationInformation' that were: (active, updated, inserted).
insertStationInformation' =
  -- Use a transaction to ensure that the database is not left in an inconsistent state.
  withPostgresTransaction . insertStationInformation'Pg

-- | 'Pg' core of 'insertStationInformation''. Demotes the currently active row for any station
-- whose API payload is meaningfully different, then inserts the newer/new payloads as the new
-- active rows. Runs outside a transaction of its own so callers (such as
-- 'insertStationInformationHistoricPg') can compose it into a larger transaction.
insertStationInformation'Pg :: [(UTCTime, AT.StationInformation)]
                            -- ^ List of 'StationInformation' from the API response.
                            -> Pg ([StationInformation], [StationInformation], [StationInformation])
                            -- ^ List of 'StationInformation' that were: (active, updated, inserted).
insertStationInformation'Pg stations = do
    -- Retrieve all active stations
    info <- runSelectReturningList $ select $
      filter_ (\inf -> _infoActive inf ==. val_ True)
      (all_ (bikeshareDb ^. bikeshareStationInformation))

    -- Pairs of (StationInformation, (UTCTime, AT.StationInformation)) where the API data is meaningfully different from the database contents.
    let newerInfo = infoHasNewer (apiInfoMap stations) (infoMap info)
    -- Station information from the API which is not already present in the database.
    let newInfo = infoNewStation (apiInfoMap stations) (infoMap info)

    -- Update the station information that is already in the database to set active = False.
    updated <- runUpdateReturningList $ update (_bikeshareStationInformation bikeshareDb)
      (\inf -> _infoActive inf <-. val_ False)
      (\inf -> _infoId inf `in_` idsToUpdate newerInfo)

    -- Insert only the stations that are not already in the database.
    inserted <- runInsertReturningList $ do
      insertStationInformationExpr (map snd newerInfo ++ newInfo)
    pure (info, updated, inserted)
   where
     infoMap    = Map.fromList . map (\inf -> ((fromIntegral . _infoStationId) inf, inf))
     apiInfoMap = Map.fromList . map (\inf -> ((AT.infoStationId . snd) inf, inf))
     infoHasNewer apiInfo info = catMaybes . Map.elems $ Map.intersectionWith stationInfoChanged apiInfo info
     infoNewStation apiInfo info = Map.elems (Map.difference apiInfo info)
     idsToUpdate = map (fromIntegral . _infoId . fst)

-- | Transactional wrapper for 'insertStationInformationHistoricPg'.
insertStationInformationHistoric :: Database :> es
                                 => [(UTCTime, AT.StationInformation)]
                                 -- ^ List of 'StationInformation' from the API response, potentially out of chronological order.
                                 -> Eff es ([StationInformation], [StationInformation])
                                 -- ^ Rows inserted: (via the normal/newer path, directly as inactive history).
insertStationInformationHistoric =
  withPostgresTransaction . insertStationInformationHistoricPg

{- | Resolve, for each @(station_id, as_of)@ pair, the @reported@ timestamp of the latest
@station_information@ row for that station with @reported <= as_of@.

Uses PostgreSQL's @CROSS JOIN LATERAL@ against @station_information_station_id_reported_id_desc_idx@
so only the matching keys are fetched instead of loading the entire @station_information@ history
into memory.
-}
lookupAsOfStationInfoKeysPg :: [(Int32, UTCTime)]
                            -> Pg (Map.Map (Int32, UTCTime) UTCTime)
lookupAsOfStationInfoKeysPg [] = pure Map.empty
lookupAsOfStationInfoKeysPg pairs = do
  let uniquePairs             = Map.keys (Map.fromList (map (, ()) pairs))
      (stationIds, asOfTimes) = unzip uniquePairs
  rows :: [(Int32, UTCTime, UTCTime)] <- liftIOWithHandle $ \conn ->
    PG.query conn
      "SELECT v.station_id, v.as_of, s.reported \
      \FROM unnest(?::int4[], ?::timestamptz[]) AS v(station_id, as_of) \
      \CROSS JOIN LATERAL ( \
      \  SELECT si.reported \
      \  FROM station_information si \
      \  WHERE si.station_id = v.station_id \
      \    AND si.reported <= v.as_of \
      \  ORDER BY si.reported DESC, si.id DESC \
      \  LIMIT 1 \
      \) s"
      (PG.PGArray stationIds, PG.PGArray asOfTimes)
  pure $ Map.fromList [ ((sid, asOf), rep) | (sid, asOf, rep) <- rows ]

-- | Fetch @station_information@ rows for an exact set of @(station_id, reported)@ primary keys.
fetchStationInfoByKeysPg :: [(Int32, UTCTime)]
                         -> Pg (Map.Map (Int32, UTCTime) StationInformation)
fetchStationInfoByKeysPg [] = pure Map.empty
fetchStationInfoByKeysPg keys = do
  let uniqueKeys = Map.keys (Map.fromList (map (, ()) keys))
  rows <- runSelectReturningList $ select $ do
    (sid, rep) <- values_ (map (\(s, r) -> (val_ s, val_ r)) uniqueKeys)
    inf        <- all_ (bikeshareDb ^. bikeshareStationInformation)
    guard_ (_infoStationId inf ==. sid &&. _infoReported inf ==. rep)
    pure inf
  pure $ Map.fromList [ ((_infoStationId inf, _infoReported inf), inf) | inf <- rows ]

{- | Insert historic (out-of-chronological-order) station information payloads without demoting
the currently active row for any station, and skipping historic rows whose fields are unchanged
from the latest existing row at or before that timestamp.

Used by the replay path: a replayed payload can be chronologically older than data already in
the database, so it must never win the "active" row for its station. A payload is /newer/ for its
station when its reported time is later than that station's currently active row's reported time,
or when the station has no active row yet; such payloads go through the normal
'insertStationInformation'Pg' path, which /does/ demote as usual. Payloads that are not newer are
diffed against the latest existing @station_information@ row at or before the payload's @reported@
time via 'stationInfoMostlyEq'; only payloads that differ (or have no prior row at or before that
timestamp) are inserted as inactive history rows (@ON CONFLICT (station_id, reported) DO NOTHING@).
-}
insertStationInformationHistoricPg :: [(UTCTime, AT.StationInformation)]
                                   -- ^ List of 'StationInformation' from the API response, potentially out of chronological order.
                                   -> Pg ([StationInformation], [StationInformation])
                                   -- ^ Rows inserted: (via the normal/newer path, directly as inactive history).
insertStationInformationHistoricPg stations = do
  activeInfo <- runSelectReturningList $ select $
    filter_ (\inf -> _infoActive inf ==. val_ True)
    (all_ (bikeshareDb ^. bikeshareStationInformation))

  let activeReportedByStation = Map.fromList (map (\inf -> ((fromIntegral . _infoStationId) inf, _infoReported inf)) activeInfo)
      isNewerThanActive (reported, apiInfo) = maybe True (reported >) (Map.lookup (AT.infoStationId apiInfo) activeReportedByStation)
      (newer, older) = partition isNewerThanActive stations

  (_, _, insertedNewer) <-
    if null newer
    then pure ([], [], [])
    else insertStationInformation'Pg newer

  insertedOlder <-
    if null older
    then pure []
    else do
      let olderKeys = map (\(reported, apiInfo) -> (fromIntegral (AT.infoStationId apiInfo), reported)) older
      priorReportedMap <- lookupAsOfStationInfoKeysPg olderKeys
      priorInfoMap     <- fetchStationInfoByKeysPg [ (sid, priorRep) | ((sid, _), priorRep) <- Map.toList priorReportedMap ]
      let shouldInsertOlder item@(reported, apiInfo) =
            let sid = fromIntegral (AT.infoStationId apiInfo)
            in case Map.lookup (sid, reported) priorReportedMap >>= \priorRep -> Map.lookup (sid, priorRep) priorInfoMap of
                 Nothing       -> True
                 Just priorRow -> _infoReported priorRow /= reported && not (stationInfoMostlyEq item priorRow)
          olderToInsert = filter shouldInsertOlder older
      if null olderToInsert
      then pure []
      else runInsertReturningList $
           insertOnConflict (bikeshareDb ^. bikeshareStationInformation)
           (insertExpressions (map (\(reported, apiInfo) -> fromJSONToBeamStationInformation reported apiInfo & infoActive .~ val_ False) olderToInsert))
           (conflictingFields primaryKey) onConflictDoNothing

  pure (insertedNewer, insertedOlder)

stationInfoChanged :: (UTCTime, AT.StationInformation) -> StationInformation -> Maybe (StationInformation, (UTCTime, AT.StationInformation))
stationInfoChanged apiInfo info
  | stationInfoMostlyEq apiInfo info = Nothing
  | otherwise = Just (info, apiInfo)

stationInfoMostlyEq (_reported, apiInfo) dbInfo =
  isEq AT.infoName a b
  && isEq AT.infoPhysicalConfiguration a b
  && isEq AT.infoLat a b
  && isEq AT.infoLon a b
  && isEq AT.infoAltitude a b
  && isEq AT.infoAddress a b
  && isEq AT.infoCapacity a b
  && isEq AT.infoIsChargingStation a b
  && isEq AT.infoRentalMethods a b
  && isEq AT.infoIsValetStation a b
  && isEq AT.infoIsVirtualStation a b
  && isEq AT.infoGroups a b
  && isEq AT.infoObcn a b
  && isEq AT.infoNearbyDistance a b
  -- Exclude volatile infoBluetoothId: PBSC rotates bluetooth_id frequently for ~150 stations,
  -- which otherwise causes massive churn in station_information (~5.65M inactive rows).
  && isEq AT.infoRideCodeSupport a b
  && isEq AT.infoRentalUris a b
  where a = apiInfo
        b = fromBeamStationInformationToJSON dbInfo
        isEq f a' b' = f a' == f b'


{- |
Insert station statuses into the database.
-}
insertStationStatus :: Database :> es
                    => [AT.StationStatus] -- ^ List of 'AT.StationStatus' from the API response.
                    -> Eff es [StationStatus]
insertStationStatus = withPostgresTransaction . insertStationStatusPg

-- | 'Pg' core of 'insertStationStatus' that advances 'station_lookup' only forward.
insertStationStatusPg :: [AT.StationStatus] -- ^ List of 'AT.StationStatus' from the API response.
                      -> Pg [StationStatus]
insertStationStatusPg [] = pure []
insertStationStatusPg apiStatus = do
  -- Fetch only (station_id, reported) for active station_information rows instead of all 21 columns.
  let stationIds :: [Int32] = map (fromIntegral . AT._statusStationId) apiStatus
  activeKeys :: [(Int32, UTCTime)] <- runSelectReturningList $ select $ do
    inf <- all_ (bikeshareDb ^. bikeshareStationInformation)
    guard_ (_infoActive inf ==. val_ True &&. _infoStationId inf `in_` map val_ stationIds)
    pure (_infoStationId inf, _infoReported inf)

  let infoMap :: IntMap.IntMap (Int32, UTCTime) =
        IntMap.fromList [ (fromIntegral sid, (sid, rep)) | (sid, rep) <- activeKeys ]
  let statusWithInfo :: [((Int32, UTCTime), AT.StationStatus)] = mapMaybe (lookupInfoId infoMap) apiStatus

  if null statusWithInfo
  then pure []
  else do
    status <- runInsertReturningList $
              insertOnConflict (bikeshareDb ^. bikeshareStationStatus)
              (insertExpressions
               (mapMaybe (\((sid, rep), sta) -> fromJSONToBeamStationStatus (StationInformationId sid rep) sta) statusWithInfo)
              ) (conflictingFields primaryKey) onConflictDoNothing

    let latestPerStation = dedupLatestStatusByStation status
    if null latestPerStation
    then pure status
    else do
      runInsert $
        insertOnConflict (bikeshareDb ^. bikeshareStationLookup)
        (insertExpressions $
         map (\ss -> StationLookup (val_ $ StationStatusId (ss ^. statusInfoId) (ss ^. statusLastReported)))
         latestPerStation
        ) (conflictingFields (_unInformationStationId . _unStatusStationId . _stnLookup))
          advanceLookupForward
      pure status
  where
    advanceLookupForward =
      onConflictUpdateSetWhere
        (\current excluded ->
           ((_unInformationReported . _unStatusStationId . _stnLookup) current <-. (_unInformationReported . _unStatusStationId . _stnLookup) excluded)
           <> ((_unStatusLastReported . _stnLookup) current <-. (_unStatusLastReported . _stnLookup) excluded))
        (\current excluded -> current_ ((_unStatusLastReported . _stnLookup) current) <. (_unStatusLastReported . _stnLookup) excluded)
    lookupInfoId infoMap status =
      case IntMap.lookup (AT._statusStationId status) infoMap of
        Nothing  -> Nothing
        Just iId -> Just (iId, status)

-- | Deduplicate 'StationStatus' rows by station ID in @O(N log N)@, keeping the row with the latest @last_reported@.
dedupLatestStatusByStation :: [StationStatus] -> [StationStatus]
dedupLatestStatusByStation =
  IntMap.elems
  . IntMap.fromListWith (\new old -> if (new ^. statusLastReported) >= (old ^. statusLastReported) then new else old)
  . map (\s -> (fromIntegral ((_unInformationStationId . _statusInfoId . _statusCommon) s), s))


-- | Transactional wrapper for 'insertStationStatusAsOfPg'.
insertStationStatusAsOf :: Database :> es
                        => [AT.StationStatus] -- ^ List of 'AT.StationStatus' from the API response, potentially out of chronological order.
                        -> Eff es [StationStatus]
insertStationStatusAsOf =
  withPostgresTransaction . insertStationStatusAsOfPg

{- | Insert station statuses linked to the station_information row that was current /as of/
each status's own @last_reported@ time, and advance 'station_lookup' only when doing so moves
it forward.

Used by the replay path: a replayed status can be chronologically older than the
currently active station_information row, so linking it to that active row (as
'insertStationStatus' does) would attribute it to the wrong station shape. Instead, for each
status this looks up every station_information row on record for that station (active or not,
unlike 'insertStationStatus') and picks the one with the latest @reported@ that is still @<=@ the
status's @last_reported@ - the row that was actually in effect at that moment. A status with no
such candidate (no info row exists at or before its @last_reported@) is dropped rather than
inserted. 'station_lookup' - which points at each station's most recently seen status - is only
advanced when the incoming status's @last_reported@ is later than the one already stored, so a
historic insert can never regress the "latest status" pointer.
-}
insertStationStatusAsOfPg :: [AT.StationStatus] -- ^ List of 'AT.StationStatus' from the API response, potentially out of chronological order.
                          -> Pg [StationStatus]
insertStationStatusAsOfPg apiStatus = do
    let statusPairs = mapMaybe (\sta -> (fromIntegral (AT._statusStationId sta),) <$> AT._statusLastReported sta) apiStatus
    asOfReportedMap <- lookupAsOfStationInfoKeysPg statusPairs

    let statusWithInfoId :: [(PrimaryKey StationInformationT Identity, AT.StationStatus)] =
          mapMaybe (asOfInfoIdFor asOfReportedMap) apiStatus

    if null statusWithInfoId
    then pure []
    else do
      status <- runInsertReturningList $
                insertOnConflict (bikeshareDb ^. bikeshareStationStatus)
                (insertExpressions
                 (mapMaybe (uncurry fromJSONToBeamStationStatus) statusWithInfoId)
                ) (conflictingFields primaryKey) onConflictDoNothing

      let latestPerStation = dedupLatestStatusByStation status
      if null latestPerStation
      then pure status
      else do
        runInsert $
          insertOnConflict (bikeshareDb ^. bikeshareStationLookup)
          (insertExpressions $
           map (\ss -> StationLookup (val_ $ StationStatusId (ss ^. statusInfoId) (ss ^. statusLastReported)))
           latestPerStation
          ) (conflictingFields (_unInformationStationId . _unStatusStationId . _stnLookup))
            -- Only advance the lookup pointer forward: an out-of-order (historic) status must never
            -- overwrite a lookup entry that already points at a later last_reported.
            (onConflictUpdateSetWhere
              (\current excluded ->
                 ((_unInformationReported . _unStatusStationId . _stnLookup) current <-. (_unInformationReported . _unStatusStationId . _stnLookup) excluded)
                 <> ((_unStatusLastReported . _stnLookup) current <-. (_unStatusLastReported . _stnLookup) excluded))
              (\current excluded -> current_ ((_unStatusLastReported . _stnLookup) current) <. (_unStatusLastReported . _stnLookup) excluded))
        pure status
  where
    -- Pick the station_information key that was current as of a status's last_reported: the
    -- latest-reported row that is not later than the status itself. Drops statuses that have no
    -- last_reported, or no station_information row on record at or before that time.
    asOfInfoIdFor asOfReportedMap status = do
      lastReported <- AT._statusLastReported status
      let sid = fromIntegral (AT._statusStationId status)
      reported <- Map.lookup (sid, lastReported) asOfReportedMap
      pure (StationInformationId sid reported, status)


{- |
Query the statuses for a station between two times.
-}
queryStationStatusBetween :: Database :> es
                          => Int                    -- ^ Station ID.
                          -> UTCTime                -- ^ Start time.
                          -> UTCTime                -- ^ End time.
                          -> Eff es [StationStatus] -- ^ List of 'StationStatus' for the given station between the given times.
queryStationStatusBetween stationId startTime endTime =
  withPostgres $ runSelectReturningList $ select $
  statusBetweenExpr (fromIntegral stationId) startTime endTime

{- |
Query the station name given a station ID.
-}
queryStationName :: Database :> es
                 => Int                   -- ^ Station ID.
                 -> Eff es (Maybe String) -- ^ Station name assosicated with the given station ID.
queryStationName stationId = do
  info <- withPostgres $ runSelectReturningOne $ selectWith $ infoByIdE [fromIntegral stationId]

  let station_name = info ^. _Just . infoName

  pure $ Just $ Text.unpack station_name


{- |
Query the station ID for given a station name, using SQL `=` semantics.

== __Examples__
Get ID for "King St W / Joe Shuster Way":

>>> queryStationId "King St W / Joe Shuster Way"
Just 7148

Get ID for "Wellesley Station Green P":

>>> queryStationId "Wellesley Station Green P"
Just 7001
-}
queryStationId :: Database :> es
               => String             -- ^ Station ID.
               -> Eff es (Maybe Int) -- ^ Station ID assosicated with the given station name, if found.
queryStationId stationName = do
  info <- withPostgres $ runSelectReturningOne $ select $ queryStationIdExpr stationName

  pure $ fromIntegral <$> info ^? _Just . infoStationId


{- | Query possible station IDs matching a given station name, using SQL `LIKE` semantics.

== __Examples__

Search for station names ending with "Green P":

>>> queryStationIdLike "%Green P"
[ (7001,"Wellesley Station Green P")
, (7050,"Richmond St E / Jarvis St Green P")
, (7112,"Liberty St / Fraser Ave Green P")
, (7789,"75 Holly St - Green P") ]

Search for station names containing "Joe Shuster":

>>> queryStationIdLike "%Joe Shuster%"
[(7148,"King St W / Joe Shuster Way")]

__Return:__ Tuples of (station ID, station name) matching the searched name, using SQL `LIKE` semantics.
-}
queryStationIdLike :: Database :> es
                   => String                -- ^ Station ID.
                   -> Eff es [(Int, String)] -- ^ Tuples of (station ID, name) for stations that matched the query.
queryStationIdLike stationName = do
  info <- withPostgres $ runSelectReturningList $ select $ queryStationIdLikeExpr stationName

  -- Return tuples of (station_id, station_name)
  pure $ map (\si -> ( si ^. infoStationId & fromIntegral
                     , si ^. infoName & Text.unpack
                     )) info

-- | Query the latest status for a station via @station_lookup@ so PostgreSQL prunes to 1 partition.
queryStationStatusLatest :: Database :> es
                         => Int                          -- ^ Station ID.
                         -> Eff es (Maybe StationStatus) -- ^ Latest 'StationStatus' for the given station.
queryStationStatusLatest station_id = withPostgres $ do
  let sid :: Int32 = fromIntegral station_id
  mLookup <- runSelectReturningOne $ select $ limit_ 1 $ do
    sl <- all_ (bikeshareDb ^. bikeshareStationLookup)
    guard_ ((_unInformationStationId . _unStatusStationId . _stnLookup) sl ==. val_ sid)
    pure sl
  case mLookup of
    Just (StationLookup (StationStatusId (StationInformationId infoSid infoRep) lastRep)) ->
      runSelectReturningOne $ select $ limit_ 1 $ do
        s <- all_ (bikeshareDb ^. bikeshareStationStatus)
        guard_ ((_unInformationStationId . _statusInfoId . _statusCommon) s ==. val_ infoSid &&.
                (_unInformationReported  . _statusInfoId . _statusCommon) s ==. val_ infoRep &&.
                (s ^. statusLastReported) ==. val_ lastRep)
        pure s
    Nothing -> pure Nothing

-- | Check whether a table has at least one row (@SELECT 1 FROM ... LIMIT 1@) without scanning the table.
queryTableNonEmpty :: (Database :> es, Beamable table, Beam.Database Postgres db)
                   => Getting (DatabaseEntity Postgres db (TableEntity table)) (DatabaseSettings Postgres BikeshareDb) (DatabaseEntity Postgres db (TableEntity table))
                   -> Eff es Bool
queryTableNonEmpty = withPostgres . queryTableNonEmptyPg

-- | 'Pg' core of 'queryTableNonEmpty'.
queryTableNonEmptyPg :: (Beamable table, Beam.Database Postgres db)
                     => Getting (DatabaseEntity Postgres db (TableEntity table)) (DatabaseSettings Postgres BikeshareDb) (DatabaseEntity Postgres db (TableEntity table))
                     -> Pg Bool
queryTableNonEmptyPg table = do
  mRow :: Maybe Int32 <- runSelectReturningOne $ select $ limit_ 1 $ do
    _ <- all_ (bikeshareDb ^. table)
    pure (as_ @Int32 (val_ (1 :: Int32)))
  pure (isJust mRow)

-- | Count the number of rows in a given table.
queryRowCount :: (Database :> es, Beamable table, Beam.Database Postgres db)
              => Getting (DatabaseEntity Postgres db (TableEntity table)) (DatabaseSettings Postgres BikeshareDb) (DatabaseEntity Postgres db (TableEntity table))
              -- ^ Lens to the table in the database.
              -> Eff es Int     -- ^ Count of rows in the specified table.
queryRowCount table = fromIntegral . fromMaybe 0 <$> withPostgres (runSelectReturningOne $ select $
    aggregate_ (\_ -> as_ @Int32 countAll_)
    (all_ (bikeshareDb ^. table)))

-- | Function to query the size of a table.
queryTableSize :: Database :> es
               => String                -- ^ Name of the table.
               -> Eff es (Maybe String) -- ^ Size of the table.
queryTableSize tableName = do
  rows <- withDbConnection $ \conn ->
    query_ conn $ fromString ("SELECT pg_size_pretty(pg_total_relation_size('" ++ tableName ++ "'))")
  pure $ case rows of
    [Only size] -> size
    _           -> Nothing

-- | Per-row return for 'querySystemStatusAtRange'. The trailing 'VehicleTypeCounts' carries
-- per-vehicle-type sums across all 11 vehicle types.
querySystemStatusAtRange :: Database :> es
                         => UTCTime -> UTCTime -> Integer
                         -> Eff es [( UTCTime
                                    , Integer, Integer, Integer, Integer
                                    , VehicleTypeCounts
                                    )]
querySystemStatusAtRange earliestTime latestTime intervalMins =
  map statusFieldsToInt <$> querySystemStatusAtRangeQ earliestTime latestTime intervalMins
  where
    statusFieldsToInt (t, ba, bd, da, dd, vta) =
      ( t
      , fromIntegral ba
      , fromIntegral bd
      , fromIntegral da
      , fromIntegral dd
      , vta
      )

-- | Insert system information into the database.
insertSystemInformation :: Database :> es
                        => UTCTime
                        -- ^ Time at which the system information was reported.
                        -> AT.SystemInformation
                        -- ^ List of 'SystemInformation' from the API response.
                        -> Eff es ([SystemInformation], [SystemInformationCount])
                        -- ^ List of 'SystemInformation' that where inserted.
insertSystemInformation reported inf =
  withPostgresTransaction $ do
    insertedInfo <- runInsertReturningList $
      insert (bikeshareDb ^. bikeshareSystemInformation)
      (insertExpressions [fromJSONToBeamSystemInformation reported inf])
    insertedInfoCount <- runInsertReturningList $
      insert (bikeshareDb ^. bikeshareSystemInformationCount)
      (insertExpressions [fromJSONToBeamSystemInformationCount reported inf])
    pure (insertedInfo, insertedInfoCount)

{- | 'Pg' core combining the two inserts 'insertSystemInformation' performs (system_information,
then system_information_count) into one action, for callers - such as the replay path - that need
to run it as part of a larger transaction rather than its own standalone transaction. The returned
count is the sum of rows inserted across /both/ tables.
-}
insertSystemInformationPg :: UTCTime
                          -- ^ Time at which the system information was reported.
                          -> AT.SystemInformation
                          -- ^ 'SystemInformation' from the API response.
                          -> Pg Int
                          -- ^ Count of rows inserted across both tables.
insertSystemInformationPg reported inf = do
  insertedInfo <- runInsertReturningList $
    insert (bikeshareDb ^. bikeshareSystemInformation)
    (insertExpressions [fromJSONToBeamSystemInformation reported inf])
  insertedInfoCount <- runInsertReturningList $
    insert (bikeshareDb ^. bikeshareSystemInformationCount)
    (insertExpressions [fromJSONToBeamSystemInformationCount reported inf])
  pure (length insertedInfo + length insertedInfoCount)

-- | Insert system information only if no row with the same @reported@ timestamp exists.
insertSystemInformationIdempotentPg :: UTCTime
                                    -> AT.SystemInformation
                                    -> Pg Int
insertSystemInformationIdempotentPg reported inf = do
  existing :: Maybe Int32 <- runSelectReturningOne $ select $ limit_ 1 $ do
    cnt <- all_ (bikeshareDb ^. bikeshareSystemInformationCount)
    guard_ (_sysInfKeyReported (_sysInfCntKey cnt) ==. val_ reported)
    pure (as_ @Int32 (val_ (1 :: Int32)))
  if isJust existing
  then pure 0
  else insertSystemInformationPg reported inf

-- | Sleep the database for a given number of seconds.
sleepDatabaseFor :: Database :> es => Int -> Eff es ()
sleepDatabaseFor seconds =
  withDbConnection $ \conn -> do
    _ :: [Only ()] <- withTransaction conn $
      query_ conn (fromString ("SELECT pg_sleep(" ++ show seconds ++ ")"))
    pure ()


-- | Lock a table and then for a given number of seconds.
lockTableAndSleep :: Database :> es => String -> Int -> Eff es ()
lockTableAndSleep tableName seconds =
  withDbConnection $ \conn -> do
    _ :: () <- withTransaction conn $ do
      _ :: Int64 <- execute_ conn (fromString ("LOCK TABLE " <> tableName <> " IN ACCESS EXCLUSIVE MODE"))
      _ :: [Only ()] <- query_ conn (fromString ("SELECT pg_sleep(" ++ show seconds ++ ")"))
      pure ()
    pure ()
