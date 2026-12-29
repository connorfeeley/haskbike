-- | Database V008 migrations.
--
-- V008 adds the @station_occupancy_buckets@ table to the Beam schema bundle.
-- The table may already exist from the pre-V008 raw migration extras, so the
-- migration command is idempotent.

module Haskbike.Database.Schema.V008.Migrations
     ( migrateDB
     , migration
     ) where

import           Control.Arrow                                    ( (>>>) )
import           Control.Monad

import           Database.Beam                                    hiding ( Database )
import           Database.Beam.Backend                            ( IsSql92DataTypeSyntax (..) )
import           Database.Beam.Migrate
import           Database.Beam.Migrate.Simple
import           Database.Beam.Postgres
import qualified Database.Beam.Postgres.Migrate                   as Pg
import           Database.Beam.Postgres.Syntax                    ( PgCommandSyntax (..), PgCommandType (..), emit )
import           Database.PostgreSQL.Simple

import           Effectful

import           Haskbike.Database.Schema.V001.Migrations         ( allowDestructive )
import qualified Haskbike.Database.Schema.V001.StationInformation as V001
import qualified Haskbike.Database.Schema.V001.StationStatus      as V001
import qualified Haskbike.Database.Schema.V001.SystemInformation  as V001
import qualified Haskbike.Database.Schema.V004.StationOccupancy   as V004
import qualified Haskbike.Database.Schema.V006.QueryLogs          as V006
import qualified Haskbike.Database.Schema.V007.BikeShare          as V007
import qualified Haskbike.Database.Schema.V007.Migrations         as V007
import qualified Haskbike.Database.Schema.V008.BikeShare          as V008
import           Haskbike.Effects.Database                        ( Database, withDbConnection, withPostgres )


createStationOccupancyBuckets :: Migration Postgres (CheckedDatabaseEntity Postgres db (TableEntity V004.StationOccupancyBucketT))
createStationOccupancyBuckets = do
  let entity = runMigrationSilenced $
        createTable "station_occupancy_buckets"
          (V004.StationOccupancyBucket
            (field "range_start"  (DataType (timestampType Nothing True)) notNull)
            (field "range_end"    (DataType (timestampType Nothing True)) notNull)
            (field "empty_thresh" int notNull)
            (field "full_thresh"  int notNull)
            (field "filled_at"    (DataType (timestampType Nothing True)) notNull))
  upDown createStationOccupancyBucketsCommand Nothing
  pure entity

-- Beam's 'createTable' emits a plain @CREATE TABLE@. Existing databases
-- already have this table from the earlier raw migration extras, so the
-- command must tolerate that case.
createStationOccupancyBucketsCommand :: PgCommandSyntax
createStationOccupancyBucketsCommand =
  PgCommandSyntax PgCommandTypeDdl $
    emit "CREATE TABLE IF NOT EXISTS public.station_occupancy_buckets ( \
         \range_start timestamptz NOT NULL, \
         \range_end timestamptz NOT NULL, \
         \empty_thresh integer NOT NULL, \
         \full_thresh integer NOT NULL, \
         \filled_at timestamptz NOT NULL DEFAULT NOW(), \
         \PRIMARY KEY (range_start, range_end, empty_thresh, full_thresh))"


migrationAddOccupancyBuckets :: CheckedDatabaseSettings Postgres V007.BikeshareDb
                             -> Migration Postgres (CheckedDatabaseSettings Postgres V008.BikeshareDb)
migrationAddOccupancyBuckets oldDb =
  V008.BikeshareDb
    <$> preserve (V007._bikeshareEndpointQueriedType     oldDb)
    <*> preserve (V007._bikeshareStationInformation      oldDb)
    <*> preserve (V007._bikeshareStationStatus           oldDb)
    <*> preserve (V007._bikeshareStationStatusChanges    oldDb)
    <*> preserve (V007._bikeshareSystemInformation       oldDb)
    <*> preserve (V007._bikeshareSystemInformationCount  oldDb)
    <*> preserve (V007._bikeshareQueryLog                oldDb)
    <*> preserve (V007._bikeshareStationLookup           oldDb)
    <*> preserve (V007._bikeshareStationOccupancy        oldDb)
    <*> createStationOccupancyBuckets


migration :: MigrationSteps Postgres () (CheckedDatabaseSettings Postgres V008.BikeshareDb)
migration =
  V007.migration >>>
  migrationStep "Add station_occupancy_buckets table to the Beam schema" migrationAddOccupancyBuckets


migrateDB :: Database :> es
          => Eff es (Maybe (CheckedDatabaseSettings Postgres V008.BikeshareDb))
migrateDB = do
  checkedDbSettings <- withPostgres $
    bringUpToDateWithHooks
    allowDestructive
    Pg.migrationBackend
    migration

  -- Idempotent raw-SQL migrations applied after the Beam chain. All are
  -- @CREATE INDEX IF NOT EXISTS@ / @ADD COLUMN IF NOT EXISTS@ / etc., so
  -- replays are no-ops.
  withDbConnection $ \conn -> void . withTransaction conn $ do
    forM_ V001.extraVehicleTypeColumnMigrations           $ \mig -> execute_ conn mig
    forM_ V001.extraInfoIndexMigrations                   $ \mig -> execute_ conn mig
    forM_ V001.extraSystemInformationCountIndexMigrations $ \mig -> execute_ conn mig
    forM_ V006.extraQueryLogsIndexMigrations              $ \mig -> execute_ conn mig
    forM_ V001.extraStatusMigrations                      $ \mig -> execute_ conn mig
    forM_ V004.extraOccupancyMigrations                   $ \mig -> execute_ conn mig
    forM_ V004.extraOccupancyKeyMigrations                $ \mig -> execute_ conn mig

  pure checkedDbSettings
