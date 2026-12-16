-- | Exploratory queries used to inspect data-integrity oddities in the BikeShare database.
module Haskbike.REPL.Oddities
     ( analyzeStationStatusCapacityMismatch
     , queryStationStatusCapacityMismatchE
     ) where

import           Control.Arrow                               ( (&&&) )
import           Control.Lens                                hiding ( reuse, (<.) )
import           Control.Monad

import           Data.Int                                    ( Int32 )
import qualified Data.List.NonEmpty                          as NE
import qualified Data.Text                                   as T
import           Data.Time

import           Database.Beam                               hiding ( Database )
import           Database.Beam.Postgres                      ( Postgres )
import qualified Database.Beam.Postgres                      as Pg
import           Database.Beam.Postgres.Full                 hiding ( insert )

import           Effectful

import           Haskbike.Database.BikeShare
import           Haskbike.Database.Operations.Utils
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                   ( Database, withPostgres )
import           Haskbike.Effects.Log                        ( Log, logInfo )


{-
The sum of the station status':
- bikes available
- bikes disabled
- docks available
- docks disabled

Should be equal to the station information's capacity.

Query where this axiom is violated (in a range).

>>> res@(count, info, status) <- unzip3 <$> (runPgDebug "haskbike" . runSelectReturningList . selectWith) (queryStationStatusCapacityMismatchE (Just 7001) (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 00 00))) (UTCTime (fromGregorian 2023 10 27) (timeOfDayToTime (TimeOfDay 06 45 00))))
-}
queryStationStatusCapacityMismatchE :: Maybe Int32 -> UTCTime -> UTCTime
                                    -> With Postgres BikeshareDb (Q Postgres BikeshareDb s (QGenExpr QValueContext Postgres s Int32, StationInformationT (QGenExpr QValueContext Postgres s), StationStatusT (QGenExpr QValueContext Postgres s)))
queryStationStatusCapacityMismatchE stationId startTime endTime = do
  statusQuery <- selecting $
                 Pg.pgNubBy_ (_statusLastReported . _statusCommon &&& (_unInformationStationId . _statusInfoId . _statusCommon)) $
                 orderBy_ (asc_ . _statusLastReported . _statusCommon) $
                 filter_' (\status ->
                            sqlBool_ (stationIdCond stationId status) &&?.
                            sqlBool_ (between_ (status ^. statusLastReported) (val_ startTime) (val_ endTime))
                         )
                 (all_ (bikeshareDb ^. bikeshareStationStatus))
  pure $ do
    status <- reuse statusQuery
    allStatusCount <- aggregate_ (\_ -> as_ @Int32 countAll_) $ reuse statusQuery

    info   <- lateral_ status $ \status' -> do
                related_ (bikeshareDb ^. bikeshareStationInformation) ((_statusInfoId . _statusCommon) status')

    guard_' (sumStatus status /=?. _infoCapacity info)

    pure (allStatusCount, info, status)


-- | Helper function to sum the variable components of the station status.
sumStatus :: Num (Columnar f1 Int32) => StationStatusT f1 -> Columnar f1 Int32
sumStatus status = status ^. statusNumBikesAvailable +
                   status ^. statusNumBikesDisabled +
                   status ^. statusNumDocksAvailable +
                   status ^. statusNumDocksDisabled

-- | Query for the station status capacity mismatch and analyze the results.
analyzeStationStatusCapacityMismatch :: (Database :> es, Log :> es) => Maybe Int32 -> UTCTime -> UTCTime -> Eff es [(Int32, StationInformation, StationStatus)]
analyzeStationStatusCapacityMismatch stationId startTime endTime = do
  _mismatched@(count, info, status) <- unzip3 <$> (withPostgres . runSelectReturningList . selectWith)
    (queryStationStatusCapacityMismatchE stationId startTime endTime)
  processMismatchedRecords $ zip3 count info status
  pure $ zip3 count info status

processMismatchedRecords :: Log :> es => [(Int32, StationInformation, StationStatus)] -> Eff es ()
processMismatchedRecords mismatched = do
  logInfo $ "Queried " <> (T.pack . show . maximum) count <> " status rows total"
  logInfo $ (T.pack . show . length) mismatched <> " status rows didn't match capacity"
  logInfo $ "Min capacity: " <> (T.pack . show . minimum) (map _infoCapacity info)
  logInfo $ "Max capacity: " <> (T.pack . show . maximum) (map _infoCapacity info)
  logInfo "Frequency of sums: "
  forM_ frequencies $ \freq ->
    logInfo $ "    " <> showFreq freq
  logInfo $ "    " <> (T.pack . show . maximum) (map _infoCapacity info) <> ": " <> (T.pack . show) rowsOkay <> " times"
  where
    rowsOkay = (fromIntegral . maximum $ count) - length mismatched
    count = map (view _1) mismatched
    info = map (view _2) mismatched
    status = map (view _3) mismatched
    frequencies = frequency (map sumStatus status)

showFreq :: (Ord a, Show a) => (Int, a) -> T.Text
showFreq (count, x) = T.pack $ show x <> ": " <> show count <> " times"

frequency :: Ord a => [a] -> [(Int,a)]
frequency []     = []
frequency (x:xs) = map (NE.length &&& NE.head) $ NE.group $ NE.sort $ x NE.:| xs
