-- |

module Haskbike.Server.API.Static
     ( staticApiLink
     , staticHandler
     ) where

import           Haskbike.Server.Routes.Static

import           Servant
import           Servant.Server.Generic


-- * API to serve static files.

staticHandler :: StaticAPI (AsServerT m)
staticHandler =  StaticAPI $ serveDirectoryWebApp "static-files"

staticApiLink :: Link
staticApiLink = fieldLink staticApi
