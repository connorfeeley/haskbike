{-# LANGUAGE DataKinds #-}

module Haskbike.ServerConfig
     ( ServerConfig (..)
     , ServerEffects
     , defaultServerConfig
     ) where

import           Data.Fixed                          ( Pico )
import qualified Data.Text                           as T
import           Data.Time                           ( TimeZone )

import           Effectful
import           Effectful.Concurrent                ( Concurrent )
import           Effectful.Error.Static              ( Error )
import           Effectful.Reader.Static             ( Reader )

import           Haskbike.Effects.Database           ( Database )
import           Haskbike.Effects.Log                ( Log )
import           Haskbike.Server.Cache.ChargingInfra ( ChargingInfraCache, newChargingInfraCache )
import           Haskbike.Server.Cache.ServerCaches  ( ServerCaches )
import           Haskbike.Server.ExternalAssets      ( ExternalAssetLocation (..) )

import qualified Servant                             as S


data ServerConfig = ServerConfig
  { serverPort               :: !Int
  , serverTimeoutSeconds     :: !Int
  , serverGzipCompression    :: !Bool
  , serverMaxIntervals       :: !Pico
  , serverContactEmail       :: !T.Text
  , serverAssets             :: !ExternalAssetLocation
  , serverChargingInfraCache :: !ChargingInfraCache
  }

type ServerEffects =
  '[ Error S.ServerError
   , Reader ServerConfig
   , Reader ServerCaches
   , Reader TimeZone
   , Database
   , Log
   , Concurrent
   , IOE
   ]

defaultServerConfig :: IO ServerConfig
defaultServerConfig = do
  cache <- newChargingInfraCache
  pure ServerConfig
    { serverPort               = 8081
    , serverTimeoutSeconds     = 5 * 60
    , serverGzipCompression    = True
    , serverMaxIntervals       = 20
    , serverContactEmail       = "bikes@cfeeley.org"
    , serverAssets             = ExternalAssetCDN
    , serverChargingInfraCache = cache
    }
