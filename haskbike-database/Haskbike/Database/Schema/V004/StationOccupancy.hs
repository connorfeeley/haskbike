{-# LANGUAGE DeriveAnyClass            #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}

-- | Table to store station occupancy calculations.

module Haskbike.Database.Schema.V004.StationOccupancy
     ( EmptyFull (..)
     , EmptyFullRecord (..)
     , PrimaryKey (..)
     , StationOccupancy
     , StationOccupancyBucket
     , StationOccupancyBucketId
     , StationOccupancyBucketT (..)
     , StationOccupancyId
     , StationOccupancyT (..)
     , createStationOccupancy
     , emptyFullFromSecs
     , extraOccupancyKeyMigrations
     , extraOccupancyMigrations
     , occBucketEmptyThresh
     , occBucketFilledAt
     , occBucketFullThresh
     , occBucketRangeEnd
     , occBucketRangeStart
     , stnOccCalculated
     , stnOccEmptySec
     , stnOccEmptyThresh
     , stnOccFullSec
     , stnOccFullThresh
     , stnOccInfo
     , stnOccRangeEnd
     , stnOccRangeStart
     , stnOccupancyBucketModification
     , stnOccupancyModification
     ) where

import           Control.Lens                                     hiding ( (.=) )

import           Data.Aeson
import           Data.Int                                         ( Int32 )
import           Data.String                                      ( IsString, fromString )
import qualified Data.Text                                        as T
import           Data.Time

import           Database.Beam
import           Database.Beam.Backend                            ( IsSql92DataTypeSyntax (..) )
import           Database.Beam.Migrate
import           Database.Beam.Postgres

import           Haskbike.Database.CustomExpressions
import           Haskbike.Database.Schema.V001.StationInformation as V001
import           Haskbike.Database.Tables.StationStatus


data StationOccupancyT f where
  StationOccupancy :: { _stnOccInfo        :: PrimaryKey V001.StationInformationT f
                      , _stnOccCalculated  :: C f UTCTime        -- ^ The time the calculation was done.
                      , _stnOccRangeStart  :: C f UTCTime        -- ^ The start time of the occupancy calculation.
                      , _stnOccRangeEnd    :: C f UTCTime        -- ^ The end time of the occupancy calculation.
                      , _stnOccEmptyThresh :: C f Int32          -- ^ The threshold (0 + x) for the station to be considered empty.
                      , _stnOccFullThresh  :: C f Int32          -- ^ The threshold (capacity - x) for the station to be considered full.
                      , _stnOccEmptySec    :: C f (Maybe Int32)  -- ^ The number of seconds the station was empty.
                      , _stnOccFullSec     :: C f (Maybe Int32)  -- ^ The number of seconds the station was full.
                      } -> StationOccupancyT f
  deriving (Generic, Beamable)

type StationOccupancy   = StationOccupancyT Identity
type StationOccupancyId = PrimaryKey StationOccupancyT Identity
deriving instance Show StationOccupancyId
deriving instance Show StationOccupancy
deriving instance Eq StationOccupancyId
deriving instance Eq StationOccupancy

instance Table StationOccupancyT where
  data PrimaryKey StationOccupancyT f =
    StationOccupancyId { _unStnOccInfo        :: PrimaryKey StationInformationT f
                       , _unStnOccRangeStart  :: C f UTCTime
                       , _unStnOccRangeEnd    :: C f UTCTime
                       , _unStnOccEmptyThresh :: C f Int32
                       , _unStnOccFullThresh  :: C f Int32
                       }
    deriving (Generic, Beamable)
  primaryKey = StationOccupancyId <$> _stnOccInfo
                                  <*> _stnOccRangeStart
                                  <*> _stnOccRangeEnd
                                  <*> _stnOccEmptyThresh
                                  <*> _stnOccFullThresh

-- * 'StationOccupancy' Lenses
stnOccInfo        :: Getter (StationOccupancyT Identity) (PrimaryKey V001.StationInformationT Identity)
stnOccCalculated  :: Lens' (StationOccupancyT f) (C f UTCTime)
stnOccRangeStart  :: Lens' (StationOccupancyT f) (C f UTCTime)
stnOccRangeEnd    :: Lens' (StationOccupancyT f) (C f UTCTime)
stnOccEmptyThresh :: Lens' (StationOccupancyT f) (C f Int32)
stnOccFullThresh  :: Lens' (StationOccupancyT f) (C f Int32)
stnOccEmptySec    :: Lens' (StationOccupancyT f) (C f (Maybe Int32))
stnOccFullSec     :: Lens' (StationOccupancyT f) (C f (Maybe Int32))
stnOccInfo = to _stnOccInfo
StationOccupancy _ (LensFor stnOccCalculated)  _ _ _ _ _ _ = tableLenses
StationOccupancy _ _ (LensFor stnOccRangeStart)  _ _ _ _ _ = tableLenses
StationOccupancy _ _ _ (LensFor stnOccRangeEnd)    _ _ _ _ = tableLenses
StationOccupancy _ _ _ _ (LensFor stnOccEmptyThresh) _ _ _ = tableLenses
StationOccupancy _ _ _ _ _ (LensFor stnOccFullThresh)  _ _ = tableLenses
StationOccupancy _ _ _ _ _ _ (LensFor stnOccEmptySec)    _ = tableLenses
StationOccupancy _ _ _ _ _ _ _ (LensFor stnOccFullSec)     = tableLenses


-- | Table tracking completed all-stations occupancy cache buckets so single-station
-- fills never poison subsequent all-stations cache lookups.
data StationOccupancyBucketT f where
  StationOccupancyBucket :: { _occBucketRangeStart  :: C f UTCTime
                            , _occBucketRangeEnd    :: C f UTCTime
                            , _occBucketEmptyThresh :: C f Int32
                            , _occBucketFullThresh  :: C f Int32
                            , _occBucketFilledAt    :: C f UTCTime
                            } -> StationOccupancyBucketT f
  deriving (Generic, Beamable)

type StationOccupancyBucket   = StationOccupancyBucketT Identity
type StationOccupancyBucketId = PrimaryKey StationOccupancyBucketT Identity
deriving instance Show StationOccupancyBucketId
deriving instance Show StationOccupancyBucket
deriving instance Eq StationOccupancyBucketId
deriving instance Eq StationOccupancyBucket

instance Table StationOccupancyBucketT where
  data PrimaryKey StationOccupancyBucketT f =
    StationOccupancyBucketId { _unOccBucketRangeStart  :: C f UTCTime
                             , _unOccBucketRangeEnd    :: C f UTCTime
                             , _unOccBucketEmptyThresh :: C f Int32
                             , _unOccBucketFullThresh  :: C f Int32
                             }
    deriving (Generic, Beamable)
  primaryKey = StationOccupancyBucketId <$> _occBucketRangeStart
                                        <*> _occBucketRangeEnd
                                        <*> _occBucketEmptyThresh
                                        <*> _occBucketFullThresh

-- * 'StationOccupancyBucket' Lenses
occBucketRangeStart  :: Lens' (StationOccupancyBucketT f) (C f UTCTime)
occBucketRangeEnd    :: Lens' (StationOccupancyBucketT f) (C f UTCTime)
occBucketEmptyThresh :: Lens' (StationOccupancyBucketT f) (C f Int32)
occBucketFullThresh  :: Lens' (StationOccupancyBucketT f) (C f Int32)
occBucketFilledAt    :: Lens' (StationOccupancyBucketT f) (C f UTCTime)
StationOccupancyBucket (LensFor occBucketRangeStart)  _ _ _ _ = tableLenses
StationOccupancyBucket _ (LensFor occBucketRangeEnd)    _ _ _ = tableLenses
StationOccupancyBucket _ _ (LensFor occBucketEmptyThresh) _ _ = tableLenses
StationOccupancyBucket _ _ _ (LensFor occBucketFullThresh)  _ = tableLenses
StationOccupancyBucket _ _ _ _ (LensFor occBucketFilledAt)    = tableLenses

-- | Table modifications for 'StationOccupancyBucketT' table.
stnOccupancyBucketModification :: EntityModification (DatabaseEntity be db) be (TableEntity StationOccupancyBucketT)
stnOccupancyBucketModification =
  setEntityName "station_occupancy_buckets" <> modifyTableFields tableModification
  { _occBucketRangeStart  = "range_start"
  , _occBucketRangeEnd    = "range_end"
  , _occBucketEmptyThresh = "empty_thresh"
  , _occBucketFullThresh  = "full_thresh"
  , _occBucketFilledAt    = "filled_at"
  }


-- * Table modifications and migrations.


-- | Table modifications for 'StationOccupancy' table.
stnOccupancyModification :: EntityModification (DatabaseEntity be db) be (TableEntity StationOccupancyT)
stnOccupancyModification =
  setEntityName "station_occupancy" <> modifyTableFields tableModification
  { _stnOccInfo        = V001.StationInformationId "station_id" "reported"
  , _stnOccCalculated  = "calculated"
  , _stnOccRangeStart  = "range_start"
  , _stnOccRangeEnd    = "range_end"
  , _stnOccEmptyThresh = "empty_thresh"
  , _stnOccFullThresh  = "full_thresh"
  , _stnOccEmptySec    = "empty_sec"
  , _stnOccFullSec     = "full_sec"
  }

-- | Migration for the StationOccupancy table.
createStationOccupancy :: Migration Postgres (CheckedDatabaseEntity Postgres db (TableEntity StationOccupancyT))
createStationOccupancy =
  createTable "station_occupancy" $ StationOccupancy
  { _stnOccInfo = V001.StationInformationId (field "station_id" int notNull
                                            )
                                            (field "reported" (DataType (timestampType Nothing True)) notNull
                                            )
  , _stnOccCalculated  = field "calculated"   (DataType (timestampType Nothing True)) notNull (defaultTo_ currentTimestampUtc_)
  , _stnOccRangeStart  = field "range_start"  (DataType (timestampType Nothing True)) notNull
  , _stnOccRangeEnd    = field "range_end"    (DataType (timestampType Nothing True)) notNull
  , _stnOccEmptyThresh = field "empty_thresh" int notNull
  , _stnOccFullThresh  = field "full_thresh"  int notNull
  , _stnOccEmptySec    = field "empty_sec"    (maybeType int)
  , _stnOccFullSec     = field "full_sec"     (maybeType int)
  }


extraOccupancyMigrations :: IsString a => [a]
extraOccupancyMigrations = extraOccupancyConstraint "station_occupancy" "station_information" "fk_station_occupancy" ["station_id", "reported"] ["station_id", "reported"]

-- | Idempotent UNIQUE constraint on the Beam @StationOccupancyT@
-- primary-key columns @(station_id, reported, range_start, range_end,
-- empty_thresh, full_thresh)@, range-lookup index, and full-bucket tracking table
-- @station_occupancy_buckets@ (preventing single-station fills from poisoning
-- all-stations cache lookups).
--
-- Checks @pg_constraint@ before adding the constraint instead of dropping and
-- recreating it on every startup.
extraOccupancyKeyMigrations :: IsString a => [a]
extraOccupancyKeyMigrations = map (fromString . T.unpack)
  [ "DO $$ BEGIN "
    <> "IF NOT EXISTS (SELECT 1 FROM pg_constraint WHERE conname = 'uniq_station_occupancy' AND conrelid = 'public.station_occupancy'::regclass) THEN "
    <> "ALTER TABLE public.station_occupancy ADD CONSTRAINT uniq_station_occupancy UNIQUE ("
    <> T.intercalate ", " ["station_id", "reported", "range_start", "range_end", "empty_thresh", "full_thresh"]
    <> "); "
    <> "END IF; END $$"
  , "CREATE INDEX IF NOT EXISTS station_occupancy_range_idx ON public.station_occupancy (range_start, range_end, empty_thresh, full_thresh, station_id)"
  , "CREATE TABLE IF NOT EXISTS public.station_occupancy_buckets ("
    <> "range_start timestamptz NOT NULL, "
    <> "range_end timestamptz NOT NULL, "
    <> "empty_thresh integer NOT NULL, "
    <> "full_thresh integer NOT NULL, "
    <> "filled_at timestamptz NOT NULL DEFAULT NOW(), "
    <> "PRIMARY KEY (range_start, range_end, empty_thresh, full_thresh))"
  ]

extraOccupancyConstraint :: IsString a => T.Text -> T.Text -> T.Text -> [T.Text] -> [T.Text] -> [a]
extraOccupancyConstraint tableName foreignTableName constraintName columns foreignColumns =
  map (fromString . T.unpack)
  [ "DO $$ BEGIN "
    <> "IF NOT EXISTS (SELECT 1 FROM pg_constraint WHERE conname = '" <> constraintName
    <> "' AND conrelid = '" <> qualifiedTable <> "'::regclass) THEN "
    <> "ALTER TABLE " <> qualifiedTable <> " ADD CONSTRAINT " <> constraintName
    <> " FOREIGN KEY (" <> columnsList <> ") REFERENCES "
    <> qualifiedForeignTable <> " (" <> foreignColumnsList <> ") ON UPDATE CASCADE; "
    <> "END IF; END $$"
  ]
  where
    qualifiedTable        = "public." <> tableName
    qualifiedForeignTable = "public." <> foreignTableName
    columnsList           = T.intercalate ", " columns
    foreignColumnsList    = T.intercalate ", " foreignColumns


-- * Associated utility types and functions.

data EmptyFull where
  EmptyFull :: { _emptyTime :: Maybe NominalDiffTime
               , _fullTime  :: Maybe NominalDiffTime
               } -> EmptyFull
  deriving (Generic, Show, Eq)

emptyFullFromSecs :: Integral a => Maybe a -> Maybe a -> EmptyFull
emptyFullFromSecs empty full = EmptyFull emptyTime fullTime
  where
    emptyTime = secondsToNominalDiffTime . fromIntegral <$> empty
    fullTime  = secondsToNominalDiffTime . fromIntegral <$> full

instance ToJSON EmptyFull where
  toJSON record =
    object [ "empty" .= _emptyTime record
           , "full"  .= _fullTime  record
           ]

-- | Type for serializing to JSON for the station empty/full list.
data EmptyFullRecord where
  EmptyFullRecord :: { _emptyFullInformation :: StationInformation
                     , _emptyFullStatus      :: StationStatus
                     , _emptyFullDurations   :: EmptyFull
                     } -> EmptyFullRecord

instance ToJSON EmptyFullRecord where
  toJSON record =
    object [ "station_information" .= fromBeamStationInformationToJSON  (_emptyFullInformation record)
           , "station_status"      .= fromBeamStationStatusToJSON       (_emptyFullStatus   record)
           , "durations"           .= _emptyFullDurations   record
           ]
