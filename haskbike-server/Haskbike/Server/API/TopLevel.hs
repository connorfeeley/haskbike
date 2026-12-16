{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}

-- | This module contains the top-level route handlers.

module Haskbike.Server.API.TopLevel
     ( server
     ) where

import           Data.Time                            ( TimeZone )

import           Effectful
import           Effectful.Concurrent                 ( Concurrent )
import           Effectful.Error.Static               ( Error )
import           Effectful.Reader.Static              ( Reader, asks )

import           Haskbike.Effects.Database            ( Database )
import           Haskbike.Effects.Log                 ( Log )
import           Haskbike.Server.API.Components
import           Haskbike.Server.API.Data
import           Haskbike.Server.API.Debug
import           Haskbike.Server.API.Static
import           Haskbike.Server.API.Visualization
import           Haskbike.Server.Cache.ServerCaches   ( ServerCaches )
import           Haskbike.Server.Page.IndexPage
import           Haskbike.Server.Page.SideMenu
import           Haskbike.Server.RobotsTXT
import           Haskbike.Server.Routes.TopLevel
import           Haskbike.Server.Routes.Visualization
import           Haskbike.ServerConfig                ( ServerConfig (..) )

import           Servant                              hiding ( (:>) )
import           Servant.Server.Generic


-- | The API handlers.
server :: (Database :> es, Log :> es, Reader ServerConfig :> es, Reader ServerCaches :> es, Reader TimeZone :> es, Error ServerError :> es, Concurrent :> es, IOE :> es)
       => API (AsServerT (Eff es))
server = API { parentDebugApi   = parentDebugApiHandler
             , homePage         = homePageHandler
             , dataApi          = statusHandler
             , visualizationApi = visualizationHandler
             , componentsApi    = componentsHandler
             , static           = staticHandler
             , robotsTxtFile    = robotsHandler
             }

-- * Handlers.

-- | Handler render the home page.
homePageHandler :: Reader ServerConfig :> es
                => Eff es (PureSideMenu IndexPage)
homePageHandler = do
  contactEmail <- asks serverContactEmail
  sideMenu $
    IndexPage { _stationStatusLink = fieldLink pageForStation
              , _contactEmail      = contactEmail
              }
