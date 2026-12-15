-- | Miscellaneous GBFS client utilities for interactive REPL testing.
module Haskbike.REPL.Client
     ( fromRight'
     , unsafeQuery
     ) where

import           Effectful

import           Haskbike.API.ClientLifted    ( runQueryM )
import           Haskbike.API.ResponseWrapper ( ResponseWrapper, _respData )
import           Haskbike.Effects.GbfsClient  ( GbfsClient )

import           Servant.Client               ( ClientM )


-- | Fetch from the bikeshare API unsafely. Throws an error if the request fails to decode.
unsafeQuery :: GbfsClient :> es => ClientM (ResponseWrapper b) -> Eff es b
unsafeQuery endpoint = do
  statusResponse <- runQueryM endpoint
  pure $ _respData (fromRight' statusResponse)

fromRight' :: Either l r -> r
fromRight' (Right x) = x
fromRight' _         = error "fromRight', given a Left"
