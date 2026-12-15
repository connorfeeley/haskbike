{-# LANGUAGE DeriveAnyClass            #-}
{-# LANGUAGE DerivingVia               #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE UndecidableInstances      #-}

-- | V007 station_lookup table definition.
--
-- Re-types the foreign-key reference to 'V007.StationStatusT' with zero SQL DDL changes
-- so Beam 'references_'' joins against V007 'StationStatusT' typecheck.

module Haskbike.Database.Schema.V007.StationLookup
     ( PrimaryKey (StationLookupId, _unStnLookup)
     , StationLookup
     , StationLookupId
     , StationLookupT (..)
     , extraLookupMigrations
     , migrateStationLookup
     , stnLookup
     , stnLookupModification
     ) where

import           Control.Lens

import           Database.Beam
import           Database.Beam.Migrate
import           Database.Beam.Postgres

import           Haskbike.Database.Schema.V001.StationInformation ( PrimaryKey (StationInformationId) )
import qualified Haskbike.Database.Schema.V001.StationStatus      as V001
import           Haskbike.Database.Schema.V002.StationLookup      ( extraLookupMigrations )
import qualified Haskbike.Database.Schema.V002.StationLookup      as V002
import           Haskbike.Database.Schema.V007.StationStatus      as V007


data StationLookupT f where
  StationLookup :: { _stnLookup :: PrimaryKey V007.StationStatusT f
                   } -> StationLookupT f
  deriving (Generic, Beamable)

type StationLookup   = StationLookupT Identity
type StationLookupId = PrimaryKey StationLookupT Identity
deriving instance Show StationLookupId
deriving instance Show StationLookup

instance Table StationLookupT where
  data PrimaryKey StationLookupT f =
    StationLookupId { _unStnLookup :: PrimaryKey V007.StationStatusT f
                    }
    deriving (Generic, Beamable)
  primaryKey = StationLookupId <$> _stnLookup

stnLookup :: Getter (StationLookupT Identity) (PrimaryKey V007.StationStatusT Identity)
stnLookup = to _stnLookup

stnLookupModification :: EntityModification (DatabaseEntity be db) be (TableEntity StationLookupT)
stnLookupModification =
  setEntityName "station_lookup" <> modifyTableFields tableModification
  { _stnLookup = V007.StationStatusId (StationInformationId "info_station_id" "info_reported") "status_last_reported"
  }

-- | Zero-DDL migration step re-typing @station_lookup@ from 'V001.StationStatusT' to 'V007.StationStatusT'.
migrateStationLookup :: CheckedDatabaseEntity Postgres db (TableEntity V002.StationLookupT)
                     -> Migration Postgres (CheckedDatabaseEntity Postgres db' (TableEntity StationLookupT))
migrateStationLookup old =
  alterTable old $ \tbl ->
    let V001.StationStatusId infoId lastRep = V002._stnLookup tbl
    in pure (StationLookup (V007.StationStatusId infoId lastRep))
