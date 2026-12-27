{-# LANGUAGE AllowAmbiguousTypes       #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE PartialTypeSignatures     #-}
{-# LANGUAGE Rank2Types                #-}

-- Signatures of beam-related functions are incredibly verbose, so let's settle for partial type signatures.
-- Sometimes it is straight up impossible to write the types down because of ambiguous types.
{-# OPTIONS_GHC -fno-warn-partial-type-signatures -fno-warn-missing-signatures #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | This module contains operations to query the number of dockings, undockings,
-- and charging events for stations.

module Haskbike.Database.Operations.Dockings
     ( queryChargingEventsCount
     , queryChargingEventsTotal
     , queryDockingEventsCount
     , queryDockingEventsTotal
     ) where


import           Control.Lens                                hiding ( reuse, (.=), (<.) )

import           Data.Int                                    ( Int32 )
import           Data.Maybe                                  ( fromMaybe )

import           Database.Beam                               hiding ( Database )
import           Database.Beam.Postgres                      ( Postgres )
import           Database.Beam.Postgres.Full                 ( lateral_ )
import           Database.Beam.Query.CTE                     ( QAnyScope )
import           Database.Beam.Query.Internal                ( QAgg, QWindowExpr )

import           Effectful

import           Haskbike.API.VehicleType
import           Haskbike.Database.BikeShare
import           Haskbike.Database.EventCounts
import           Haskbike.Database.Expressions               ( winVal_ )
import           Haskbike.Database.Operations.Utils          ( infoStationIdCond, latestThresholdTime )
import           Haskbike.Database.StatusVariationQuery
import           Haskbike.Database.Tables.StationInformation
import           Haskbike.Database.Tables.StationStatus
import           Haskbike.Effects.Database                   ( Database, withPostgres )


-- | Per-row docking/undocking deltas across all 11 vehicle types for a single
-- 'StatusVariationQuery' scan of @station_status@.
dockingLaggedCte :: StatusVariationQuery
                 -> With Postgres BikeshareDb
                      (ReusableQ Postgres BikeshareDb
                        ( QGenExpr QValueContext Postgres QAnyScope Int32
                        , VehicleTypeMixin (QGenExpr QValueContext Postgres QAnyScope)
                        ))
dockingLaggedCte variation =
  selecting $
    withWindow_
      (\s -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) s))
                    (orderPartitionBy_ ( (asc_ . _statusLastReported . _statusCommon) s
                                       , (asc_ . _unInformationReported . _statusInfoId . _statusCommon) s
                                       ))
                    noBounds_)
      (\s w ->
        ( (_unInformationStationId . _statusInfoId . _statusCommon) s
        , dockingDeltas s w
        ))
      (filter_ (filterFor_ variation) (all_ (bikeshareDb ^. bikeshareStationStatus)))
  where
    dockingDeltas :: StationStatusT (QExpr Postgres s')
                  -> QWindow Postgres s'
                  -> VehicleTypeMixin (QWindowExpr Postgres s')
    dockingDeltas s w =
      let delta col = winVal_ col - (lagWithDefault_ col (val_ (1 :: Int32)) col `over_` w)
      in VehicleTypeMixin
           (delta (s ^. vehicleTypesAvailableBoost))
           (delta (s ^. vehicleTypesAvailableIconic))
           (delta (s ^. vehicleTypesAvailableEfit))
           (delta (s ^. vehicleTypesAvailableEfitG5))
           (delta (s ^. vehicleTypesAvailableChloe))
           (delta (s ^. vehicleTypesAvailableCosmo))
           (delta (s ^. vehicleTypesAvailableAstro))
           (delta (s ^. vehicleTypesAvailableMetro))
           (delta (s ^. vehicleTypesAvailableMetroBase))
           (delta (s ^. vehicleTypesAvailableMetroConnected))
           (delta (s ^. vehicleTypesAvailableTrailer))

dockingAggExprs :: VehicleTypeMixin (QExpr Postgres s)
                -> (VehicleTypeMixin (QAgg Postgres s), VehicleTypeMixin (QAgg Postgres s))
dockingAggExprs d =
  let undock x = cast_ (fromMaybe_ (val_ (0 :: Int32)) (sum_ x `filterWhere_` (x <. val_ 0))) int
      dock   x = cast_ (fromMaybe_ (val_ (0 :: Int32)) (sum_ x `filterWhere_` (x >. val_ 0))) int
  in ( VehicleTypeMixin
         (undock (_availableBoost          d))
         (undock (_availableIconic         d))
         (undock (_availableEfit           d))
         (undock (_availableEfitG5         d))
         (undock (_availableChloe          d))
         (undock (_availableCosmo          d))
         (undock (_availableAstro          d))
         (undock (_availableMetro          d))
         (undock (_availableMetroBase      d))
         (undock (_availableMetroConnected d))
         (undock (_availableTrailer        d))
     , VehicleTypeMixin
         (dock (_availableBoost          d))
         (dock (_availableIconic         d))
         (dock (_availableEfit           d))
         (dock (_availableEfitG5         d))
         (dock (_availableChloe          d))
         (dock (_availableCosmo          d))
         (dock (_availableAstro          d))
         (dock (_availableMetro          d))
         (dock (_availableMetroBase      d))
         (dock (_availableMetroConnected d))
         (dock (_availableTrailer        d))
     )

-- | Query the number of dockings and undockings for each matching station.
--
-- Projects only the 11 vehicle-type deltas into the window sort and resolves
-- each station's latest 'StationInformation' via @CROSS JOIN LATERAL (... LIMIT 1)@
-- on @station_information_station_id_reported_id_desc_idx@ instead of scanning all
-- 5.65M historical rows.
queryDockingEventsCount :: Database :> es
                        => StatusVariationQuery -> Eff es [DockingEventsCount]
queryDockingEventsCount variation = do
  rows <- withPostgres $ runSelectReturningList $ selectWith $ do
    lagged <- dockingLaggedCte variation
    agg <- selecting $
      aggregate_ (\(sid, d) ->
        let (undocks, docks) = dockingAggExprs d
        in (group_ sid, undocks, docks))
        (reuse lagged)
    pure $ do
      (sid, undocks, docks) <- reuse agg
      si <- lateral_ sid $ \sid' ->
        limit_ 1 $
        orderBy_ (\info -> (desc_ (_infoReported info), desc_ (_infoId info))) $ do
          info <- all_ (bikeshareDb ^. bikeshareStationInformation)
          guard_ (_infoStationId info ==. sid' &&.
                  maybe (val_ True) (\latestT -> _infoReported info <=. val_ latestT) (latestThresholdTime variation))
          pure info
      pure (si, undocks, docks)
  pure $ map toDockingEventsCount rows
  where
    toDockingEventsCount (station, undocks, docks) =
      DockingEventsCount station variation
        (EventsCountResult Boost          (fromIntegral (_availableBoost          undocks)) (fromIntegral (_availableBoost          docks)))
        (EventsCountResult Iconic         (fromIntegral (_availableIconic         undocks)) (fromIntegral (_availableIconic         docks)))
        (EventsCountResult EFit           (fromIntegral (_availableEfit           undocks)) (fromIntegral (_availableEfit           docks)))
        (EventsCountResult EFitG5         (fromIntegral (_availableEfitG5         undocks)) (fromIntegral (_availableEfitG5         docks)))
        (EventsCountResult CHLOE          (fromIntegral (_availableChloe          undocks)) (fromIntegral (_availableChloe          docks)))
        (EventsCountResult Cosmo          (fromIntegral (_availableCosmo          undocks)) (fromIntegral (_availableCosmo          docks)))
        (EventsCountResult Astro          (fromIntegral (_availableAstro          undocks)) (fromIntegral (_availableAstro          docks)))
        (EventsCountResult Metro          (fromIntegral (_availableMetro          undocks)) (fromIntegral (_availableMetro          docks)))
        (EventsCountResult MetroBase      (fromIntegral (_availableMetroBase      undocks)) (fromIntegral (_availableMetroBase      docks)))
        (EventsCountResult MetroConnected (fromIntegral (_availableMetroConnected undocks)) (fromIntegral (_availableMetroConnected docks)))
        (EventsCountResult Trailer        (fromIntegral (_availableTrailer        undocks)) (fromIntegral (_availableTrailer        docks)))

-- | System-wide (or single-station) 1-row aggregate docking/undocking totals across all
-- 11 vehicle types, without joining @station_information@ or decoding per-station rows.
queryDockingEventsTotal :: Database :> es
                        => StatusVariationQuery -> Eff es [EventsCountResult]
queryDockingEventsTotal variation = do
  mRow <- withPostgres $ runSelectReturningOne $ selectWith $ do
    lagged <- dockingLaggedCte variation
    pure $ aggregate_ (\(_sid, d) -> dockingAggExprs d) (reuse lagged)
  pure $ case mRow of
    Just (undocks, docks) ->
      [ EventsCountResult Boost          (fromIntegral (_availableBoost          undocks)) (fromIntegral (_availableBoost          docks))
      , EventsCountResult Iconic         (fromIntegral (_availableIconic         undocks)) (fromIntegral (_availableIconic         docks))
      , EventsCountResult EFit           (fromIntegral (_availableEfit           undocks)) (fromIntegral (_availableEfit           docks))
      , EventsCountResult EFitG5         (fromIntegral (_availableEfitG5         undocks)) (fromIntegral (_availableEfitG5         docks))
      , EventsCountResult CHLOE          (fromIntegral (_availableChloe          undocks)) (fromIntegral (_availableChloe          docks))
      , EventsCountResult Cosmo          (fromIntegral (_availableCosmo          undocks)) (fromIntegral (_availableCosmo          docks))
      , EventsCountResult Astro          (fromIntegral (_availableAstro          undocks)) (fromIntegral (_availableAstro          docks))
      , EventsCountResult Metro          (fromIntegral (_availableMetro          undocks)) (fromIntegral (_availableMetro          docks))
      , EventsCountResult MetroBase      (fromIntegral (_availableMetroBase      undocks)) (fromIntegral (_availableMetroBase      docks))
      , EventsCountResult MetroConnected (fromIntegral (_availableMetroConnected undocks)) (fromIntegral (_availableMetroConnected docks))
      , EventsCountResult Trailer        (fromIntegral (_availableTrailer        undocks)) (fromIntegral (_availableTrailer        docks))
      ]
    Nothing ->
      map (\vt -> EventsCountResult vt 0 0)
        [ Boost, Iconic, EFit, EFitG5, CHLOE, Cosmo, Astro, Metro, MetroBase, MetroConnected, Trailer ]


---------------------------------

chargingLaggedCte :: StatusVariationQuery
                  -> (forall s. Q Postgres BikeshareDb s (QExpr Postgres s Int32))
                  -> With Postgres BikeshareDb
                       (ReusableQ Postgres BikeshareDb
                         ( QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         , QGenExpr QValueContext Postgres QAnyScope Int32
                         ))
chargingLaggedCte variation chargingStationIdsQ =
  selecting $
    withWindow_
      (\s -> frame_ (partitionBy_ ((_unInformationStationId . _statusInfoId . _statusCommon) s))
                    (orderPartitionBy_ ( (asc_ . _statusLastReported . _statusCommon) s
                                       , (asc_ . _unInformationReported . _statusInfoId . _statusCommon) s
                                       ))
                    noBounds_)
      (\s w ->
        let delta col = winVal_ col - (lagWithDefault_ col (val_ (1 :: Int32)) col `over_` w)
        in ( (_unInformationStationId . _statusInfoId . _statusCommon) s
           , delta (s ^. statusNumBikesDisabled)
           , delta (s ^. vehicleTypesAvailableEfit)
           , delta (s ^. vehicleTypesAvailableEfitG5)
           , delta (s ^. vehicleTypesAvailableCosmo)
           , delta (s ^. vehicleTypesAvailableAstro)
           , delta (s ^. vehicleTypesAvailableMetro)
           ))
      (do
        s <- all_ (bikeshareDb ^. bikeshareStationStatus)
        guard_ (((_unInformationStationId . _statusInfoId . _statusCommon) s `inQuery_` chargingStationIdsQ) &&.
                filterFor_ variation s)
        pure s)

chargingAggExprs :: ( QExpr Postgres s Int32
                    , QExpr Postgres s Int32
                    , QExpr Postgres s Int32
                    , QExpr Postgres s Int32
                    , QExpr Postgres s Int32
                    , QExpr Postgres s Int32
                    )
                 -> ( QAgg Postgres s Int32
                    , QAgg Postgres s Int32
                    , QAgg Postgres s Int32
                    , QAgg Postgres s Int32
                    , QAgg Postgres s Int32
                    , QAgg Postgres s Int32
                    )
chargingAggExprs (dDis, dEfit, dG5, dCosmo, dAstro, dMetro) =
  let sumPos cond x = cast_ (fromMaybe_ (val_ (0 :: Int32)) (sum_ x `filterWhere_` cond)) int
      anyEbikePos   = dEfit >. val_ 0 ||. dG5 >. val_ 0 ||. dCosmo >. val_ 0 ||. dAstro >. val_ 0 ||. dMetro >. val_ 0
  in ( sumPos (dDis <. val_ 0 &&. anyEbikePos)      dDis
     , sumPos (dDis <. val_ 0 &&. dEfit  >. val_ 0) dEfit
     , sumPos (dDis <. val_ 0 &&. dG5    >. val_ 0) dG5
     , sumPos (dDis <. val_ 0 &&. dCosmo >. val_ 0) dCosmo
     , sumPos (dDis <. val_ 0 &&. dAstro >. val_ 0) dAstro
     , sumPos (dDis <. val_ 0 &&. dMetro >. val_ 0) dMetro
     )

-- | Query the number of charging events per active charging station.
--
-- Pre-filters to active charging stations first (~56 stations vs ~1,169 total)
-- so @station_status@ scanning and window sorting only touch charging stations.
--
-- Returns 7-tuple per row: (StationInformation, totalDisabledChange, dEFit, dEFitG5, dCosmo, dAstro, dMetro).
-- CHLOE is mechanical and not tracked here. Boost is treated as mechanical for charging purposes (matches existing API behaviour).
queryChargingEventsCount :: Database :> es
                         => StatusVariationQuery
                         -> Eff es [(StationInformation, Int32, Int32, Int32, Int32, Int32, Int32)]
queryChargingEventsCount variation =
  withPostgres $ runSelectReturningList $ selectWith $ do
    chargingStations <- selectingMaterialized $ do
      si <- all_ (bikeshareDb ^. bikeshareStationInformation)
      guard_ (_infoIsChargingStation si ==. val_ True &&.
              _infoActive si ==. val_ True &&.
              infoStationIdCond (_statusQueryStationId variation) si)
      pure si
    lagged <- chargingLaggedCte variation (_infoStationId <$> reuse chargingStations)
    agg <- selecting $
      aggregate_ (\(sid, dDis, dEfit, dG5, dCosmo, dAstro, dMetro) ->
        let (tot, cEfit, cG5, cCosmo, cAstro, cMetro) =
              chargingAggExprs (dDis, dEfit, dG5, dCosmo, dAstro, dMetro)
        in (group_ sid, tot, cEfit, cG5, cCosmo, cAstro, cMetro))
        (reuse lagged)
    pure $ do
      (sid, tot, cEfit, cG5, cCosmo, cAstro, cMetro) <- reuse agg
      cs <- reuse chargingStations
      guard_ (_infoStationId cs ==. sid)
      pure (cs, tot, cEfit, cG5, cCosmo, cAstro, cMetro)

-- | System-wide (or single-station) 1-row aggregate charging totals across active charging stations:
-- @(totalDisabledChange, dEFit, dEFitG5, dCosmo, dAstro, dMetro)@.
queryChargingEventsTotal :: Database :> es
                         => StatusVariationQuery
                         -> Eff es (Int32, Int32, Int32, Int32, Int32, Int32)
queryChargingEventsTotal variation =
  fromMaybe (0, 0, 0, 0, 0, 0) <$> (withPostgres $ runSelectReturningOne $ selectWith $ do
    chargingStations <- selectingMaterialized $ do
      si <- all_ (bikeshareDb ^. bikeshareStationInformation)
      guard_ (_infoIsChargingStation si ==. val_ True &&.
              _infoActive si ==. val_ True &&.
              infoStationIdCond (_statusQueryStationId variation) si)
      pure (_infoStationId si)
    lagged <- chargingLaggedCte variation (reuse chargingStations)
    pure $
      aggregate_ (\(_sid, dDis, dEfit, dG5, dCosmo, dAstro, dMetro) ->
        chargingAggExprs (dDis, dEfit, dG5, dCosmo, dAstro, dMetro))
        (reuse lagged))
