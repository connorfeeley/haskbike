-- | Static asset serving with browser Cache-Control max-age headers.

module Haskbike.Server.API.Static
     ( staticApiLink
     , staticHandler
     ) where

import           Haskbike.Server.Routes.Static

import           Servant
import           Servant.Server.Generic

import           WaiAppStatic.Storage.Filesystem ( defaultWebAppSettings )
import           WaiAppStatic.Types              ( MaxAge (MaxAgeSeconds), ssMaxAge )


-- * API to serve static files.

staticHandler :: StaticAPI (AsServerT m)
staticHandler = StaticAPI $
  serveDirectoryWith (defaultWebAppSettings "static-files")
    { ssMaxAge = MaxAgeSeconds 86400
    }

staticApiLink :: Link
staticApiLink = fieldLink staticApi
