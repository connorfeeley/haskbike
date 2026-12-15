-- | Database V004 migrations.

module Haskbike.Database.Schema.V004.Migrations
     ( migrateDB
     , migration
     ) where

import           Control.Arrow                                  ( (>>>) )
import           Control.Monad

import           Database.Beam.Migrate
import           Database.Beam.Migrate.Simple
import           Database.Beam.Postgres
import qualified Database.Beam.Postgres.Migrate                 as Pg
import           Database.PostgreSQL.Simple

import           Effectful

import           Haskbike.Database.Schema.V001.Migrations       ( allowDestructive )
import qualified Haskbike.Database.Schema.V001.StationStatus    as V001
import qualified Haskbike.Database.Schema.V003.BikeShare        as V003
import qualified Haskbike.Database.Schema.V003.Migrations       as V003
import qualified Haskbike.Database.Schema.V004.BikeShare        as V004
import qualified Haskbike.Database.Schema.V004.StationOccupancy as V004
import           Haskbike.Effects.Database                      ( Database, withDbConnection, withPostgres )

migrationStationOccupancy :: CheckedDatabaseSettings Postgres V003.BikeshareDb
                          -> Migration Postgres (CheckedDatabaseSettings Postgres V004.BikeshareDb)
migrationStationOccupancy oldDb =
  V004.BikeshareDb
    <$> preserve (V003._bikeshareEndpointQueriedType oldDb)
    <*> preserve (V003._bikeshareStationInformation oldDb)
    <*> preserve (V003._bikeshareStationStatus oldDb)
    -- Add a new table with the same structure as station_status to store *only* changed rows.
    <*> preserve (V003._bikeshareStationStatusChanges oldDb)
    <*> preserve (V003._bikeshareSystemInformation oldDb)
    <*> preserve (V003._bikeshareSystemInformationCount oldDb)
    <*> preserve (V003._bikeshareQueryLog oldDb)
    <*> preserve (V003._bikeshareStationLookup oldDb)
    <*> V004.createStationOccupancy

migration :: MigrationSteps Postgres () (CheckedDatabaseSettings Postgres V004.BikeshareDb)
migration =
  V003.migration >>>
  migrationStep description migrationStationOccupancy
  where
    description = "Add station status changes table (station_status_changes) to store only station_status rows that differ from the previous row (by station ID)"

migrateDB :: Database :> es
          => Eff es (Maybe (CheckedDatabaseSettings Postgres V004.BikeshareDb))
migrateDB = do
  checkedDbSettings <- withPostgres $
    bringUpToDateWithHooks
    allowDestructive
    Pg.migrationBackend
    migration

  -- Execute extra migrations.
  withDbConnection $ \conn -> void . withTransaction conn $ do
    -- Idempotent ADD COLUMN IF NOT EXISTS for the per-vehicle-type columns. This is needed for
    -- existing databases that pre-date the schema extension; bringUpToDateWithHooks may not
    -- emit ALTER TABLE for fields added retroactively to an already-applied migration step.
    forM_ V001.extraVehicleTypeColumnMigrations $ \mig -> execute_ conn mig
    forM_ V004.extraOccupancyMigrations         $ \mig -> execute_ conn mig

  pure checkedDbSettings
