-- | This module provides a lifted version of the Haskbike.Haskbike.API.Client module.

module Haskbike.API.ClientLifted
     ( liftClientM
     , runQueryM
       -- Lifted API client functions
     , stationInformationM
     , stationStatusM
     , systemInformationM
     , systemPricingPlansM
     , systemRegionsM
     , vehicleTypesM
     , versionsM
     ) where

import           Control.Monad.Catch             ( MonadCatch, MonadThrow, throwM )

import           Data.Aeson                      ( Object )

import           Effectful

import           Haskbike.API.APIVersion
import           Haskbike.API.BikeShare
import           Haskbike.API.BikeShareAPI
import           Haskbike.API.Client
import           Haskbike.API.ResponseWrapper
import           Haskbike.API.StationInformation
import           Haskbike.API.StationStatus
import           Haskbike.API.SystemInformation
import           Haskbike.API.SystemPricingPlan
import           Haskbike.API.SystemRegion
import           Haskbike.API.VehicleTypeFull
import           Haskbike.Effects.GbfsClient     ( GbfsClient, runGbfsQuery )
import           Haskbike.Effects.Log            ( Log, logException )

import           Prelude                         hiding ( log )

import           Servant.Client


runQueryM :: GbfsClient :> es => ClientM a -> Eff es (Either ClientError a)
runQueryM = runGbfsQuery


liftClientM :: (GbfsClient :> es, Log :> es) => ClientM a -> Eff es a
liftClientM clientM = do
  eitherResult <- runGbfsQuery clientM
  case eitherResult of
    Left err -> do
      logException err
      throwM err
    Right res -> return res


versionsM :: (GbfsClient :> es, Log :> es)
          => Eff es (ResponseWrapper [APIVersion])
versionsM = liftClientM versions

vehicleTypesM :: (GbfsClient :> es, Log :> es)
              => Eff es (ResponseWrapper [VehicleTypeFull])
vehicleTypesM = liftClientM vehicleTypes

stationInformationM :: (GbfsClient :> es, Log :> es)
                    => Eff es (ResponseWrapper [StationInformation])
stationInformationM = liftClientM stationInformation

stationStatusM :: (GbfsClient :> es, Log :> es)
               => Eff es (ResponseWrapper [StationStatus])
stationStatusM = liftClientM stationStatus

systemRegionsM :: (GbfsClient :> es, Log :> es)
               => Eff es (ResponseWrapper [SystemRegion])
systemRegionsM = liftClientM systemRegions

systemInformationM :: (GbfsClient :> es, Log :> es)
                   => Eff es (ResponseWrapper SystemInformation)
systemInformationM = liftClientM systemInformation

systemPricingPlansM :: (GbfsClient :> es, Log :> es)
                    => Eff es (ResponseWrapper [SystemPricingPlan])
systemPricingPlansM = liftClientM systemPricingPlans
