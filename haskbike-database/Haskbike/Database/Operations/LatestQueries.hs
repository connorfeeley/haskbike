-- | This module contains the functions to query the latest queries from the database.

module Haskbike.Database.Operations.LatestQueries
     ( queryLatestQueries
     ) where

import           Database.Beam                      hiding ( Database )

import           Effectful

import           Haskbike.Database.Expressions
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Database          ( Database, withPostgres )


queryLatestQueries :: Database :> es => Eff es [QueryLog]
queryLatestQueries = withPostgres . runSelectReturningList $ select queryLatestQueryLogsE
