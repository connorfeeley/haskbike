{-# LANGUAGE DeriveAnyClass            #-}
{-# LANGUAGE DerivingVia               #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE UndecidableInstances      #-}

-- | V007 Toronto vehicle type columns (adds MetroBase, MetroConnected, and Trailer).

module Haskbike.Database.Schema.V007.VehicleTypeMixin
     ( VehicleTypeCounts
     , VehicleTypeMixin (..)
     , availableAstro
     , availableBoost
     , availableChloe
     , availableCosmo
     , availableEfit
     , availableEfitG5
     , availableIconic
     , availableMetro
     , availableMetroBase
     , availableMetroConnected
     , availableTrailer
     , vehicleTypeFields
     , vehicleTypesAvailable
     ) where

import           Control.Lens

import           Data.Int
import           Data.String                   ( IsString (fromString) )

import           Database.Beam
import           Database.Beam.Postgres        ( Postgres )
import           Database.Beam.Postgres.Syntax ( pgTextType )

-- | Vehicle type available columns (11 types).
--
-- New constructors should be added to the end so existing positional
-- pattern matches in dependent modules don't silently shift fields.
data VehicleTypeMixin f where
  VehicleTypeMixin :: { _availableBoost          :: Columnar f Int32
                      , _availableIconic         :: Columnar f Int32
                      , _availableEfit           :: Columnar f Int32
                      , _availableEfitG5         :: Columnar f Int32
                      , _availableChloe          :: Columnar f Int32
                      , _availableCosmo          :: Columnar f Int32
                      , _availableAstro          :: Columnar f Int32
                      , _availableMetro          :: Columnar f Int32
                      , _availableMetroBase      :: Columnar f Int32
                      , _availableMetroConnected :: Columnar f Int32
                      , _availableTrailer        :: Columnar f Int32
                      } -> VehicleTypeMixin f
  deriving (Generic, Beamable)

type VehicleTypeCounts = VehicleTypeMixin Identity
deriving instance Show (VehicleTypeMixin Identity)
deriving instance Eq (VehicleTypeMixin Identity)

vehicleTypeFields :: IsString (Columnar f Int32) => String -> VehicleTypeMixin f
vehicleTypeFields b =
  VehicleTypeMixin (fromString (b <> "boost"))
                   (fromString (b <> "iconic"))
                   (fromString (b <> "efit"))
                   (fromString (b <> "efit_g5"))
                   (fromString (b <> "chloe"))
                   (fromString (b <> "cosmo"))
                   (fromString (b <> "astro"))
                   (fromString (b <> "metro"))
                   (fromString (b <> "metro_base"))
                   (fromString (b <> "metro_connected"))
                   (fromString (b <> "trailer"))

vehicleTypesAvailable :: DataType Postgres VehicleTypeCounts
vehicleTypesAvailable = DataType pgTextType

-- | VehicleType Lenses
availableBoost          :: Lens' VehicleTypeCounts Int32
availableIconic         :: Lens' VehicleTypeCounts Int32
availableEfit           :: Lens' VehicleTypeCounts Int32
availableEfitG5         :: Lens' VehicleTypeCounts Int32
availableChloe          :: Lens' VehicleTypeCounts Int32
availableCosmo          :: Lens' VehicleTypeCounts Int32
availableAstro          :: Lens' VehicleTypeCounts Int32
availableMetro          :: Lens' VehicleTypeCounts Int32
availableMetroBase      :: Lens' VehicleTypeCounts Int32
availableMetroConnected :: Lens' VehicleTypeCounts Int32
availableTrailer        :: Lens' VehicleTypeCounts Int32

VehicleTypeMixin (LensFor availableBoost)          _ _ _ _ _ _ _ _ _ _ = tableLenses
VehicleTypeMixin _ (LensFor availableIconic)         _ _ _ _ _ _ _ _ _ = tableLenses
VehicleTypeMixin _ _ (LensFor availableEfit)           _ _ _ _ _ _ _ _ = tableLenses
VehicleTypeMixin _ _ _ (LensFor availableEfitG5)         _ _ _ _ _ _ _ = tableLenses
VehicleTypeMixin _ _ _ _ (LensFor availableChloe)          _ _ _ _ _ _ = tableLenses
VehicleTypeMixin _ _ _ _ _ (LensFor availableCosmo)          _ _ _ _ _ = tableLenses
VehicleTypeMixin _ _ _ _ _ _ (LensFor availableAstro)          _ _ _ _ = tableLenses
VehicleTypeMixin _ _ _ _ _ _ _ (LensFor availableMetro)          _ _ _ = tableLenses
VehicleTypeMixin _ _ _ _ _ _ _ _ (LensFor availableMetroBase)      _ _ = tableLenses
VehicleTypeMixin _ _ _ _ _ _ _ _ _ (LensFor availableMetroConnected) _ = tableLenses
VehicleTypeMixin _ _ _ _ _ _ _ _ _ _ (LensFor availableTrailer)        = tableLenses
