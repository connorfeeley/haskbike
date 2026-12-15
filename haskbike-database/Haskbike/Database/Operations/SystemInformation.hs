-- | This module contains the database operations for the system information.

module Haskbike.Database.Operations.SystemInformation
     ( queryLatestSystemInfo
     ) where

import           Data.Time

import           Database.Beam                              hiding ( Database )

import           Effectful

import           Haskbike.Database.Expressions
import           Haskbike.Database.Tables.SystemInformation
import           Haskbike.Effects.Database                  ( Database, withPostgres )


-- | When both bounds are supplied, runs the time-bounded variant
-- ('queryLatestSystemInfoBetweenE'), which scans only the requested range
-- before deduping unique count tuples; this avoids a full-table scan and
-- a cross-history dedup. When either bound is 'Nothing', falls back to
-- the original all-time query (used by the visualization page, which
-- doesn't pass bounds in its data URL).
queryLatestSystemInfo :: Database :> es
                      => Maybe UTCTime -> Maybe UTCTime -> Eff es [SystemInformationCount]
queryLatestSystemInfo (Just startT) (Just endT) =
  withPostgres . runSelectReturningList . selectWith $
    queryLatestSystemInfoBetweenE startT endT
queryLatestSystemInfo _ _ =
  withPostgres . runSelectReturningList . selectWith $ queryLatestSystemInfoE
