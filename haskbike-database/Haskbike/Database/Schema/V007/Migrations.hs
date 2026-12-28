-- | Database V007 migrations.
--
-- V007 adds @vehicle_types_available_metro_base@, @vehicle_types_available_metro_connected@,
-- and @vehicle_types_available_trailer@ to @station_status@ and @station_status_changes@
-- via Beam 'alterTable' \/ 'addColumn', chaining sequentially from V006.

module Haskbike.Database.Schema.V007.Migrations
     ( migrateDB
     , migration
     ) where

import           Control.Arrow                                    ( (>>>) )
import           Control.Monad

import           Database.Beam.Migrate
import           Database.Beam.Migrate.Simple
import           Database.Beam.Postgres
import qualified Database.Beam.Postgres.Migrate                   as Pg
import           Database.PostgreSQL.Simple

import           Effectful

import           Haskbike.Database.Schema.V001.Migrations         ( allowDestructive )
import qualified Haskbike.Database.Schema.V001.QueryLogs          as V001
import qualified Haskbike.Database.Schema.V001.StationInformation as V001
import qualified Haskbike.Database.Schema.V001.StationStatus      as V001
import qualified Haskbike.Database.Schema.V001.SystemInformation  as V001
import qualified Haskbike.Database.Schema.V004.StationOccupancy   as V004
import qualified Haskbike.Database.Schema.V006.BikeShare          as V006
import qualified Haskbike.Database.Schema.V006.Migrations         as V006
import qualified Haskbike.Database.Schema.V006.QueryLogs          as V006
import qualified Haskbike.Database.Schema.V007.BikeShare          as V007
import qualified Haskbike.Database.Schema.V007.StationLookup      as V007
import qualified Haskbike.Database.Schema.V007.StationStatus      as V007
import           Haskbike.Effects.Database                        ( Database, withDbConnection, withPostgres )


migrationAddVehicleTypes :: CheckedDatabaseSettings Postgres V006.BikeshareDb
                         -> Migration Postgres (CheckedDatabaseSettings Postgres V007.BikeshareDb)
migrationAddVehicleTypes oldDb =
  V007.BikeshareDb
    <$> preserve (V006._bikeshareEndpointQueriedType    oldDb)
    <*> preserve (V006._bikeshareStationInformation     oldDb)
    <*> V007.migrateStationStatusAddVehicleTypes (V006._bikeshareStationStatus        oldDb)
    <*> V007.migrateStationStatusAddVehicleTypes (V006._bikeshareStationStatusChanges oldDb)
    <*> preserve (V006._bikeshareSystemInformation      oldDb)
    <*> preserve (V006._bikeshareSystemInformationCount oldDb)
    <*> preserve (V006._bikeshareQueryLog               oldDb)
    <*> V007.migrateStationLookup (V006._bikeshareStationLookup oldDb)
    <*> preserve (V006._bikeshareStationOccupancy       oldDb)


migration :: MigrationSteps Postgres () (CheckedDatabaseSettings Postgres V007.BikeshareDb)
migration =
  V006.migration >>>
  migrationStep description migrationAddVehicleTypes
  where
    description = "Add metro_base, metro_connected, and trailer vehicle type columns to station_status and station_status_changes."


migrateDB :: Database :> es
          => Eff es (Maybe (CheckedDatabaseSettings Postgres V007.BikeshareDb))
migrateDB = do
  checkedDbSettings <- withPostgres $
    bringUpToDateWithHooks
    allowDestructive
    Pg.migrationBackend
    migration

  withDbConnection $ \conn -> void . withTransaction conn $ do
    forM_ V001.extraVehicleTypeColumnMigrations           $ \mig -> execute_ conn mig
    forM_ V001.extraInfoIndexMigrations                   $ \mig -> execute_ conn mig
    forM_ V001.extraSystemInformationCountIndexMigrations $ \mig -> execute_ conn mig
    forM_ V001.extraInfoMigrations                        $ \mig -> execute_ conn mig
    forM_ V001.extraQueriesMigrations                     $ \mig -> execute_ conn mig
    forM_ V007.extraLookupMigrations                      $ \mig -> execute_ conn mig
    forM_ V006.extraQueryLogsIndexMigrations              $ \mig -> execute_ conn mig
    forM_ V001.extraStatusMigrations                      $ \mig -> execute_ conn mig
    forM_ V004.extraOccupancyMigrations                   $ \mig -> execute_ conn mig
    forM_ V004.extraOccupancyKeyMigrations                $ \mig -> execute_ conn mig

  pure checkedDbSettings
