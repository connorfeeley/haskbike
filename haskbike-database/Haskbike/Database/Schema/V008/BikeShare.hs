-- | V008 Database schema for BikeShare.
--
-- V008 adds @station_occupancy_buckets@ to the Beam schema bundle so its
-- queries use 'BikeshareDb' directly. The table shape is reused from
-- 'Haskbike.Database.Schema.V004.StationOccupancy'.

{-# LANGUAGE DeriveAnyClass            #-}
{-# LANGUAGE DeriveGeneric             #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE FlexibleInstances         #-}
{-# LANGUAGE ImpredicativeTypes        #-}
{-# LANGUAGE MultiParamTypeClasses     #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE UndecidableInstances      #-}

module Haskbike.Database.Schema.V008.BikeShare
     ( BikeshareDb (..)
     , bikeshareDb
     , bikeshareQueryLog
     , bikeshareStationInformation
     , bikeshareStationLookup
     , bikeshareStationOccupancy
     , bikeshareStationOccupancyBuckets
     , bikeshareStationStatus
     , bikeshareStationStatusChanges
     , bikeshareSystemInformation
     , bikeshareSystemInformationCount
     ) where

import           Control.Lens                                     ( Lens' )

import           Database.Beam
import           Database.Beam.Postgres
import           Database.Beam.Postgres.CustomTypes

import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Schema.V001.StationInformation as V001
import           Haskbike.Database.Schema.V001.SystemInformation  as V001
import           Haskbike.Database.Schema.V004.StationOccupancy   as V004
import           Haskbike.Database.Schema.V006.QueryLogs          as V006
import           Haskbike.Database.Schema.V007.StationLookup      as V007
import           Haskbike.Database.Schema.V007.StationStatus      as V007


data BikeshareDb f where
  BikeshareDb :: { _bikeshareEndpointQueriedType      :: f (PgType EndpointQueried)
                 , _bikeshareStationInformation       :: f (TableEntity V001.StationInformationT)
                 , _bikeshareStationStatus            :: f (TableEntity V007.StationStatusT)
                 , _bikeshareStationStatusChanges     :: f (TableEntity V007.StationStatusT)
                 , _bikeshareSystemInformation        :: f (TableEntity V001.SystemInformationT)
                 , _bikeshareSystemInformationCount   :: f (TableEntity V001.SystemInformationCountT)
                 , _bikeshareQueryLog                 :: f (TableEntity V006.QueryLogT)
                 , _bikeshareStationLookup            :: f (TableEntity V007.StationLookupT)
                 , _bikeshareStationOccupancy         :: f (TableEntity V004.StationOccupancyT)
                 , _bikeshareStationOccupancyBuckets  :: f (TableEntity V004.StationOccupancyBucketT)
                 } -> BikeshareDb f
  deriving (Generic, Database Postgres)

bikeshareDb :: DatabaseSettings Postgres BikeshareDb
bikeshareDb = defaultDbSettings `withDbModification`
  dbModification
  { _bikeshareStationInformation     = V001.stationInformationModification
  , _bikeshareStationStatus          = V007.stationStatusModification "station_status"
  , _bikeshareStationStatusChanges   = V007.stationStatusModification "station_status_changes"
  , _bikeshareSystemInformation      = V001.systemInformationModification
  , _bikeshareSystemInformationCount = V001.systemInformationCountModification
  , _bikeshareQueryLog               = V006.queryLogModification
  , _bikeshareStationLookup          = V007.stnLookupModification
  , _bikeshareStationOccupancy       = V004.stnOccupancyModification
  , _bikeshareStationOccupancyBuckets = V004.stnOccupancyBucketModification
  }

-- * Lenses
bikeshareStationInformation        :: Lens' (BikeshareDb f) (f (TableEntity V001.StationInformationT))
bikeshareStationStatus             :: Lens' (BikeshareDb f) (f (TableEntity V007.StationStatusT))
bikeshareStationStatusChanges      :: Lens' (BikeshareDb f) (f (TableEntity V007.StationStatusT))
bikeshareSystemInformation         :: Lens' (BikeshareDb f) (f (TableEntity V001.SystemInformationT))
bikeshareSystemInformationCount    :: Lens' (BikeshareDb f) (f (TableEntity V001.SystemInformationCountT))
bikeshareQueryLog                  :: Lens' (BikeshareDb f) (f (TableEntity V006.QueryLogT))
bikeshareStationLookup             :: Lens' (BikeshareDb f) (f (TableEntity V007.StationLookupT))
bikeshareStationOccupancy          :: Lens' (BikeshareDb f) (f (TableEntity V004.StationOccupancyT))
bikeshareStationOccupancyBuckets   :: Lens' (BikeshareDb f) (f (TableEntity V004.StationOccupancyBucketT))
BikeshareDb _ (TableLens bikeshareStationInformation)     _ _ _ _ _ _ _ _ = dbLenses
BikeshareDb _ _ (TableLens bikeshareStationStatus)          _ _ _ _ _ _ _ = dbLenses
BikeshareDb _ _ _ (TableLens bikeshareStationStatusChanges)   _ _ _ _ _ _ = dbLenses
BikeshareDb _ _ _ _ (TableLens bikeshareSystemInformation)      _ _ _ _ _ = dbLenses
BikeshareDb _ _ _ _ _ (TableLens bikeshareSystemInformationCount) _ _ _ _ = dbLenses
BikeshareDb _ _ _ _ _ _ (TableLens bikeshareQueryLog)               _ _ _ = dbLenses
BikeshareDb _ _ _ _ _ _ _ (TableLens bikeshareStationLookup)          _ _ = dbLenses
BikeshareDb _ _ _ _ _ _ _ _ (TableLens bikeshareStationOccupancy)       _ = dbLenses
BikeshareDb _ _ _ _ _ _ _ _ _ (TableLens bikeshareStationOccupancyBuckets) = dbLenses
