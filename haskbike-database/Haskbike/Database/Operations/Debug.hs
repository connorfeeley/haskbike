-- | Database operations to serve the debug API.

module Haskbike.Database.Operations.Debug
     ( latestQueryErrors
     , queryErrors
     ) where

import           Database.Beam                          hiding ( Database )

import           Effectful

import           Haskbike.Database.DaysAgo
import           Haskbike.Database.Operations.QueryLogs
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Database              ( Database, withPostgres )


latestQueryErrors :: Database :> es
                  => DaysAgo
                  -> Eff es [QueryLogT Identity]
latestQueryErrors days = do
  withPostgres . runSelectReturningList . select . limit_ 100 $ latestQueryErrorsE (val_ days)


queryErrors :: Database :> es
            => Integer
            -> Eff es [QueryLogT Identity]
queryErrors limit = do
  withPostgres . runSelectReturningList . select . limit_ limit $ queryErrorsE
