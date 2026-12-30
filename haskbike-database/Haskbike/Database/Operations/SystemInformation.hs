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


-- | Returns chronological system info change points over the given bounds,
-- or over all rows when either bound is 'Nothing'.
queryLatestSystemInfo :: Database :> es
                      => Maybe UTCTime -> Maybe UTCTime -> Eff es [SystemInformationCount]
queryLatestSystemInfo (Just startT) (Just endT) =
  withPostgres . runSelectReturningList . selectWith $
    queryLatestSystemInfoBetweenE startT endT
queryLatestSystemInfo _ _ =
  withPostgres . runSelectReturningList . selectWith $ queryLatestSystemInfoE
