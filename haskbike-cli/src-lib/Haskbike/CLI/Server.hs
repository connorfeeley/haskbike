-- | CLI handler for visualization HTTP server.
module Haskbike.CLI.Server
     ( dispatchServer
     ) where

import           Data.Pool                           ( Pool )
import qualified Data.Text                           as T
import           Data.Time                           ( TimeZone )

import           Database.Beam.Postgres              ( Connection )

import           Effectful
import           Effectful.Reader.Static             ( Reader, ask )

import           Haskbike.CLI.Options
import           Haskbike.Effects.Log                ( Log, LogAction, Message, logInfo )
import           Haskbike.Server
import           Haskbike.Server.Cache.ChargingInfra ( newChargingInfraCache )
import           Haskbike.ServerConfig


-- | Dispatch CLI arguments to the visualization server.
dispatchServer :: (Log :> es, Reader TimeZone :> es, IOE :> es)
               => Bool
               -> Pool Connection
               -> LogAction IO Message
               -> ServerOptions
               -> Eff es ()
dispatchServer logDb pool logAction options = do
  tz <- ask @TimeZone

  logInfo $ "Launching visualization web server on port " <> (T.pack . show) (optServerPort options)

  chargingInfraCache <- newChargingInfraCache

  let serverCfg = ServerConfig
        { serverPort               = optServerPort options
        , serverTimeoutSeconds     = 5 * 60
        , serverGzipCompression    = True
        , serverMaxIntervals       = 20
        , serverContactEmail       = "bikes@cfeeley.org"
        , serverAssets             = optServerAssetLocation options
        , serverChargingInfraCache = chargingInfraCache
        }

  logInfo $ "Gzip compression enabled: " <> (T.pack . show) (serverGzipCompression serverCfg)

  liftIO $ serveVisualization serverCfg tz logDb pool logAction
