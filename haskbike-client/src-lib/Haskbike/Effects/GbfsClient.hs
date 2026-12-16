{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE TypeFamilies #-}

module Haskbike.Effects.GbfsClient
     ( GbfsClient (..)
     , runGbfsClient
     , runGbfsQuery
     ) where

import           Effectful
import           Effectful.Dispatch.Dynamic ( interpret, send )

import           Network.HTTP.Client        ( Manager )

import           Servant.Client             ( BaseUrl, ClientError, ClientM, mkClientEnv, runClientM )


data GbfsClient :: Effect where
  RunGbfsQuery :: ClientM a -> GbfsClient m (Either ClientError a)

type instance DispatchOf GbfsClient = 'Dynamic

runGbfsQuery :: GbfsClient :> es => ClientM a -> Eff es (Either ClientError a)
runGbfsQuery = send . RunGbfsQuery

runGbfsClient :: IOE :> es => Manager -> BaseUrl -> Eff (GbfsClient : es) a -> Eff es a
runGbfsClient mgr baseUrl = interpret $ \_ -> \case
  RunGbfsQuery q -> liftIO $ runClientM q (mkClientEnv mgr baseUrl)
