-- | CLI interface for querying the database.
module Haskbike.CLI.Query
     ( dispatchQuery
     , requestStationDataConcurrently
     ) where

import           Control.Lens
import           Control.Monad                   ( when )
import           Control.Monad.Catch             ( throwM )

import qualified Data.List                       as List
import           Data.Maybe                      ( fromMaybe )
import qualified Data.Text                       as T
import           Data.Text.Lazy                  ( Text, pack, toStrict, unlines, unpack )
import           Data.Time                       ( TimeZone )

import           Effectful
import           Effectful.Concurrent.Async      ( Concurrent, concurrently )
import           Effectful.Reader.Static         ( Reader, ask )

import           Haskbike.API.Client
import           Haskbike.API.ClientLifted
import           Haskbike.API.ResponseWrapper
import           Haskbike.API.StationInformation
import           Haskbike.API.StationStatus
import           Haskbike.CLI.Options
import           Haskbike.CLI.QueryFormat
import           Haskbike.Database.Operations
import           Haskbike.Effects.Database       ( Database )
import           Haskbike.Effects.GbfsClient     ( GbfsClient )
import           Haskbike.Effects.Log            ( Log, logDebug, logException, logInfo )

import           Prelude                         hiding ( log, unlines )

import           Servant.Client

import           Text.Pretty.Simple.Extras


-- | Dispatch CLI arguments to the query interface.
dispatchQuery :: (Database :> es, GbfsClient :> es, Log :> es, Reader TimeZone :> es, Concurrent :> es, IOE :> es)
              => QueryOptions
              -> Eff es ()
dispatchQuery options = do
  -- Update database with latest station data.
  when (optRefresh options) refreshStationData

  -- Query the database by either ID or name.
  case optQueryBy options of
    QueryByStationId stationId     -> queryByStationId   stationId
    QueryByStationName stationName -> queryByStationName stationName


-- | Refresh the database with the latest information and status from the API.
refreshStationData :: (Database :> es, GbfsClient :> es, Log :> es, Concurrent :> es)
                   => Eff es ()
refreshStationData = do
  logDebug "Concurrently fetching station information and status from API."
  (reqInfo, reqStatus) <- requestStationDataConcurrently
  logDebug "Refreshing database with latest station data."
  case (reqInfo, reqStatus) of
    (Left err, _) -> logException err >> throwM err
    (_, Left err) -> logException err >> throwM err
    (Right infoResp, Right statusResp) -> do
      insInfo   <- insertStationInformation (map (_respLastUpdated infoResp, ) (_respData infoResp))
      insStatus <- insertStationStatus      (statusResp ^. respData)
      logDebug $ "Inserted " <> (T.pack . show) (length insInfo) <> " information records and " <> (T.pack . show) (length insStatus) <> " status records."


-- | Concurrently request station information and status.
requestStationDataConcurrently :: (GbfsClient :> es, Concurrent :> es)
                               => Eff es (Either ClientError (ResponseWrapper [StationInformation]), Either ClientError (ResponseWrapper [StationStatus]))
requestStationDataConcurrently = concurrently
  (runQueryM stationInformation)
  (runQueryM stationStatus)


-- | Query the database for the station with the given ID.
queryByStationId :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                 => Int
                 -> Eff es ()
queryByStationId stationId = do
  logInfo $ toStrict $ "Querying station ID '" <> (pack . show) stationId <> "'"

  -- Try to lookup station name from the ID.
  name <- queryStationName stationId
  -- Maybe tuple of (id, name)
  let station_pair = fmap (stationId,) name

  logInfo $ toStrict $ "Station: " <> pShowCompact station_pair

  results <- mapM (queryStatus "By ID") station_pair

  liftIO $ putStrLn $ unpack $ unlines (fromMaybe [] results)


-- | Query the database for stations with names matching the given pattern.
queryByStationName :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es)
                   => MatchMethod String
                   -> Eff es ()
queryByStationName stationMatch = do
  logInfo $ toStrict $ "Querying station names like '" <> pack stationName <> "'"

  let transformer = case stationMatch of
        WildcardMatch query -> ("Wildcard", nameTransformer "%" query "%")
        ExactMatch    query -> ("Exact",    nameTransformer ""  query "")
        PrefixMatch   query -> ("Prefix",   nameTransformer ""  query "%")
        SuffixMatch   query -> ("Suffix",   nameTransformer "%" query "")

  results <- queryStationIdLike (snd transformer)
  logDebug $ toStrict $ fst transformer <> ": "    <> (pack . show) results

  resultsText <- mapM (queryStatus (unpack $ fst transformer)) results
  liftIO $ putStrLn $ unpack $ unlines (concat resultsText)

  where
    stationName = unMatchMethod stationMatch
    nameTransformer prepend name append = List.intercalate "" [prepend, name, append]

-- | Query the database for the status of the given station tuple.
queryStatus :: (Database :> es, Reader TimeZone :> es)
            => String        -- ^ Header
            -> (Int, String) -- ^ (station_id, station_name)
            -> Eff es [Text]
queryStatus header stationTuple = do
  -- Query the latest status for the given station tuple.
  resultsText <- queryAndFmtStationStatus header stationTuple
  pure $ withHeader (pack header) resultsText

queryAndFmtStationStatus :: (Database :> es, Reader TimeZone :> es)
                         => String -> (Int, String) -> Eff es [Text]
queryAndFmtStationStatus header (id', name') = do
  currentTimeZone <- ask  -- Fetch the TimeZone from the environment

  latest <- queryStationStatusLatest id'

  let status = fmap (currentTimeZone, name', ) latest

  pure $
    withHeader (pack header) (formatStationStatusResult status)
