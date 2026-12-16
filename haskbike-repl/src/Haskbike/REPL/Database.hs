-- | Ad-hoc database inspection helpers for interactive REPL use.
module Haskbike.REPL.Database
     ( printDisabledDocks
     , queryDisabledDocks
     ) where

import           Data.Int                      ( Int32 )
import qualified Data.Text                     as Text

import           Database.Beam                 hiding ( Database )

import           Effectful

import           Haskbike.Database.Expressions ( disabledDocksExpr )
import           Haskbike.Effects.Database     ( Database, withPostgres )

import           Text.Pretty.Simple.Extras     ( pPrintCompact )


-- | Query database for disabled docks, returning tuples of (name, num_docks_disabled).
queryDisabledDocks :: Database :> es => Eff es [(Text.Text, Int32)]
queryDisabledDocks = withPostgres $ runSelectReturningList $ select disabledDocksExpr

-- | Query and pretty-print disabled docks.
printDisabledDocks :: (Database :> es, IOE :> es) => Eff es ()
printDisabledDocks = queryDisabledDocks >>= pPrintCompact
