-- | CLI interface for database operations.
module Haskbike.CLI.Database
     ( dispatchDatabase
     , handleInformation
     , handleStationInformation
     , handleStationStatus
     , handleStatus
     ) where

import           Control.Lens
import           Control.Monad                                 ( unless, when )

import           Data.Foldable                                 ( for_ )
import qualified Data.Text                                     as T
import qualified Data.Text                                     as Text
import           Data.Time                                     ( NominalDiffTime, UTCTime, getCurrentTime )

import           Effectful

import           Haskbike.API.Client
import           Haskbike.API.ClientLifted                     ( runQueryM )
import           Haskbike.API.ResponseWrapper
import           Haskbike.CLI.Options
import           Haskbike.Database.BikeShare
import           Haskbike.Database.ImportExport
import           Haskbike.Database.Operations
import           Haskbike.Database.Operations.StationOccupancy ( warmStationOccupancyAllStations )
import           Haskbike.Database.Utils
import           Haskbike.Effects.Database                     ( Database )
import           Haskbike.Effects.GbfsClient                   ( GbfsClient )
import           Haskbike.Effects.Log                          ( Log, logDebug, logInfo, logWarning )

import           System.Exit                                   ( exitSuccess )

import           Text.Pretty.Simple.Extras


-- | Helper functions.

-- | Dispatch CLI arguments to the database interface.
dispatchDatabase :: (Database :> es, GbfsClient :> es, Log :> es, IOE :> es)
                 => Options -> Eff es ()
dispatchDatabase options = do
  when (optEnableMigration options) $ do
    logInfo "Migrating database."
    migrateDB
    logInfo "Migrated database."
  dispatchDatabaseCmd options (optCommand options)

dispatchDatabaseCmd :: (Database :> es, GbfsClient :> es, Log :> es, IOE :> es)
                    => Options -> Command -> Eff es ()
dispatchDatabaseCmd options (Database Migrate)                       = handleMigrate options
dispatchDatabaseCmd options (Database (Export        exportOptions)) = handleExport  options exportOptions
dispatchDatabaseCmd options (Database (Reset         resetOptions))  = handleReset   options resetOptions
dispatchDatabaseCmd _       (Database (WarmOccupancy warmOptions))   = handleWarmOccupancy warmOptions
dispatchDatabaseCmd _ _                                              = pure ()


-- | Handle 'Migrate' command.
handleMigrate :: (Database :> es, Log :> es)
              => Options -> Eff es ()
handleMigrate _options = do
  logWarning "Migrating database."
  migrateDB
  logWarning "Migrated database."

-- | Handle 'Export' command.
handleExport :: (Database :> es, Log :> es, IOE :> es) => Options -> ExportOptions -> Eff es ()
handleExport options exportOptions = do
  logWarning . T.pack $ "Exporting system_information and system_status from database "
    <> wrapBrackets database <> " to " <> wrapBrackets exportDir <> " between "
    <> wrapBrackets (show startDay) <> " and " <> wrapBrackets (show endDay)
  files <- exportDbTestData exportDir stationId startDay endDay
  logWarning $ "Exported data to: " <> (T.pack . show) files
  where
    database  = optDatabase        options
    exportDir = optExportDir       exportOptions
    startDay  = optExportStartDay  exportOptions
    endDay    = optExportEndDay    exportOptions
    stationId = optExportStationId exportOptions

    wrapBrackets content = "[" <> content <> "]"


-- | Handle the 'Reset' command.
handleReset :: (Database :> es, GbfsClient :> es, Log :> es, IOE :> es)
            => Options -> ResetOptions -> Eff es ()
handleReset options resetOptions = do
  pPrintCompact options
  pPrintCompact resetOptions
  if optResetOnly resetOptions
    then logWarning "Only resetting database..." >> dropTables >> migrateDB >> logWarning "Database reset; exiting." >> liftIO exitSuccess
    else logWarning "Resetting database..."      >> dropTables >> logWarning "Database reset." >>
         logWarning "Migrating database."        >> migrateDB  >> logWarning "Migrations performed." >>
         logInfo "Initializing database."        >> handleInformation >> liftIO exitSuccess

-- | Handle the 'WarmOccupancy' command.
--
-- Iterates the requested span list and pre-fills the @station_occupancy@
-- cache for each window ending at the anchor time. Logs a brief progress
-- line per span.
handleWarmOccupancy :: (Database :> es, Log :> es, IOE :> es)
                    => WarmOccupancyOptions -> Eff es ()
handleWarmOccupancy opts = do
  anchor <- maybe (liftIO getCurrentTime) pure (optWarmAnchorEnd opts)
  let emptyT = fromIntegral (optWarmEmptyThresh opts)
      fullT  = fromIntegral (optWarmFullThresh  opts)
      spans  = optWarmSpansDays opts
  logInfo $ "Warming station_occupancy cache; anchor=" <> T.pack (show anchor)
         <> ", spans(days)=" <> T.pack (show spans)
         <> ", empty/full thresholds=" <> T.pack (show (optWarmEmptyThresh opts, optWarmFullThresh opts))
  for_ spans $ \days -> do
    let spanSec :: NominalDiffTime
        spanSec = fromIntegral (days * 24 * 60 * 60)
    logInfo $ "  span=" <> T.pack (show days) <> "d ..."
    warmStationOccupancyAllStations emptyT fullT (anchor :: UTCTime) spanSec
  logInfo "station_occupancy warming complete."

-- | Helper for station information request.
handleInformation :: (Database :> es, GbfsClient :> es, Log :> es) => Eff es ()
handleInformation = do
  logDebug "Querying station information from database."
  numInfoRows <- queryRowCount bikeshareStationInformation
  logDebug "Queried station information from database."
  unless (0 == numInfoRows) handleStationInformation

-- | Handle station information request.
handleStationInformation :: (Database :> es, GbfsClient :> es, Log :> es) => Eff es ()
handleStationInformation = do
  logDebug "Requesting station information from API."
  stationInfo <- runQueryM stationInformation
  logDebug "Requested station information from API."

  for_ (rightToMaybe stationInfo) $ \response -> do
        let stations = response ^. respData
        let reported = response ^. respLastUpdated
        logDebug "Inserting station information into database."
        insertStationInformation (map (reported, ) stations) >>= report
        logDebug "Inserted station information into database."
  where
    report = logInfo . ("Stations inserted: " <>) . Text.pack . show . length
    rightToMaybe = either (const Nothing) Just

-- | Helper for station status request.
handleStatus :: (Database :> es, GbfsClient :> es, Log :> es) => Eff es ()
handleStatus = do
  logDebug "Querying station status from database."
  numStatusRows <- queryRowCount bikeshareStationStatus
  logDebug "Queried station status from database."
  unless (0 == numStatusRows) handleStationStatus

-- | Handle station status request.
handleStationStatus :: (Database :> es, GbfsClient :> es, Log :> es) => Eff es ()
handleStationStatus = do
  logDebug "Requesting station status from API."
  stationStatus' <- runQueryM stationStatus
  logDebug "Requested station status from API."

  for_ (rightToMaybe stationStatus') $ \response -> do
        let stations = response ^. respData
        logDebug "Inserting station status into database."
        insertStationStatus stations >>= report
        logDebug "Inserted station status into database."
  where
    report = logInfo . ("Status updated: " <>) . Text.pack . show .
      (\inserted -> length inserted + length inserted)
    rightToMaybe = either (const Nothing) Just
