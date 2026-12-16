-- |

module Haskbike.Server.Components.DockingHeader
     ( DockingHeader (..)
     , DockingTotals (..)
     , dockingHeaderFromEventCounts
     , sumDockingEvents
     ) where

import           Data.List                     ( foldl' )

import           Haskbike.API.VehicleType      ( TorontoVehicleType (..) )
import           Haskbike.Database.EventCounts
import           Haskbike.Server.Page.Utils

import           Lucid


data DockingHeader where
  DockingHeader       :: { dockingEvents :: [DockingEventsCount] } -> DockingHeader
  DockingHeaderTotals :: !DockingTotals -> DockingHeader

-- | Construct a 'DockingHeader' directly from aggregated 'EventsCountResult's
-- (e.g. returned by @queryDockingEventsTotal@).
dockingHeaderFromEventCounts :: [EventsCountResult] -> DockingHeader
dockingHeaderFromEventCounts = DockingHeaderTotals . foldl' step emptyDockingTotals
  where
    step !acc (EventsCountResult vtype un dk) = case vtype of
      Iconic         -> acc { dtIconicUn         = dtIconicUn         acc + un, dtIconicDk         = dtIconicDk         acc + dk }
      Boost          -> acc { dtBoostUn          = dtBoostUn          acc + un, dtBoostDk          = dtBoostDk          acc + dk }
      EFit           -> acc { dtEfitUn           = dtEfitUn           acc + un, dtEfitDk           = dtEfitDk           acc + dk }
      EFitG5         -> acc { dtEfitG5Un         = dtEfitG5Un         acc + un, dtEfitG5Dk         = dtEfitG5Dk         acc + dk }
      CHLOE          -> acc { dtChloeUn          = dtChloeUn          acc + un, dtChloeDk          = dtChloeDk          acc + dk }
      Cosmo          -> acc { dtCosmoUn          = dtCosmoUn          acc + un, dtCosmoDk          = dtCosmoDk          acc + dk }
      Astro          -> acc { dtAstroUn          = dtAstroUn          acc + un, dtAstroDk          = dtAstroDk          acc + dk }
      Metro          -> acc { dtMetroUn          = dtMetroUn          acc + un, dtMetroDk          = dtMetroDk          acc + dk }
      MetroBase      -> acc { dtMetroBaseUn      = dtMetroBaseUn      acc + un, dtMetroBaseDk      = dtMetroBaseDk      acc + dk }
      MetroConnected -> acc { dtMetroConnectedUn = dtMetroConnectedUn acc + un, dtMetroConnectedDk = dtMetroConnectedDk acc + dk }
      Fit            -> acc
      Trailer        -> acc

-- | Strict accumulator for single-pass aggregation of docking and undocking
-- counts across all stations.
data DockingTotals = DockingTotals
  { dtIconicUn         :: !Int
  , dtBoostUn          :: !Int
  , dtEfitUn           :: !Int
  , dtEfitG5Un         :: !Int
  , dtChloeUn          :: !Int
  , dtCosmoUn          :: !Int
  , dtAstroUn          :: !Int
  , dtMetroUn          :: !Int
  , dtMetroBaseUn      :: !Int
  , dtMetroConnectedUn :: !Int
  , dtIconicDk         :: !Int
  , dtBoostDk          :: !Int
  , dtEfitDk           :: !Int
  , dtEfitG5Dk         :: !Int
  , dtChloeDk          :: !Int
  , dtCosmoDk          :: !Int
  , dtAstroDk          :: !Int
  , dtMetroDk          :: !Int
  , dtMetroBaseDk      :: !Int
  , dtMetroConnectedDk :: !Int
  } deriving (Eq, Show)

emptyDockingTotals :: DockingTotals
emptyDockingTotals = DockingTotals 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

-- | Aggregate all docking and undocking totals in a single strict @foldl'@ pass
-- (replacing 18 separate list traversals). Matches @sumEvents@ semantics
-- (@abs . sum@ per bike category; @allBikeEvents@ excludes trailers).
sumDockingEvents :: [DockingEventsCount] -> DockingTotals
sumDockingEvents = foldl' step emptyDockingTotals
  where
    step !acc !ev = DockingTotals
      { dtIconicUn         = dtIconicUn         acc + _eventsCountUndockings (_eventsIconicCount         ev)
      , dtBoostUn          = dtBoostUn          acc + _eventsCountUndockings (_eventsBoostCount          ev)
      , dtEfitUn           = dtEfitUn           acc + _eventsCountUndockings (_eventsEfitCount           ev)
      , dtEfitG5Un         = dtEfitG5Un         acc + _eventsCountUndockings (_eventsEfitG5Count         ev)
      , dtChloeUn          = dtChloeUn          acc + _eventsCountUndockings (_eventsChloeCount          ev)
      , dtCosmoUn          = dtCosmoUn          acc + _eventsCountUndockings (_eventsCosmoCount          ev)
      , dtAstroUn          = dtAstroUn          acc + _eventsCountUndockings (_eventsAstroCount          ev)
      , dtMetroUn          = dtMetroUn          acc + _eventsCountUndockings (_eventsMetroCount          ev)
      , dtMetroBaseUn      = dtMetroBaseUn      acc + _eventsCountUndockings (_eventsMetroBaseCount      ev)
      , dtMetroConnectedUn = dtMetroConnectedUn acc + _eventsCountUndockings (_eventsMetroConnectedCount ev)
      , dtIconicDk         = dtIconicDk         acc + _eventsCountDockings   (_eventsIconicCount         ev)
      , dtBoostDk          = dtBoostDk          acc + _eventsCountDockings   (_eventsBoostCount          ev)
      , dtEfitDk           = dtEfitDk           acc + _eventsCountDockings   (_eventsEfitCount           ev)
      , dtEfitG5Dk         = dtEfitG5Dk         acc + _eventsCountDockings   (_eventsEfitG5Count         ev)
      , dtChloeDk          = dtChloeDk          acc + _eventsCountDockings   (_eventsChloeCount          ev)
      , dtCosmoDk          = dtCosmoDk          acc + _eventsCountDockings   (_eventsCosmoCount          ev)
      , dtAstroDk          = dtAstroDk          acc + _eventsCountDockings   (_eventsAstroCount          ev)
      , dtMetroDk          = dtMetroDk          acc + _eventsCountDockings   (_eventsMetroCount          ev)
      , dtMetroBaseDk      = dtMetroBaseDk      acc + _eventsCountDockings   (_eventsMetroBaseCount      ev)
      , dtMetroConnectedDk = dtMetroConnectedDk acc + _eventsCountDockings   (_eventsMetroConnectedCount ev)
      }

instance ToHtml DockingHeader where
  toHtmlRaw = toHtml
  toHtml params = do
    div_ $ do
      div_ [class_ "tooltip"] $ do
        label_ [ for_ "undockings"
               , class_ "tooltip"
               ] (h3_ "Trips Started")
        div_ [class_ "tooltip-bottom"] $ do -- Tooltip content
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Iconic: "   <> span_ [class_ "pure-u-1-2"] (showth (abs (dtIconicUn totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Boost: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtBoostUn  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "E-Fit: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtEfitUn   totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "E-Fit G5: " <> span_ [class_ "pure-u-1-2"] (showth (abs (dtEfitG5Un totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "CHLOE: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtChloeUn  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Cosmo: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtCosmoUn  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Astro: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtAstroUn  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Metro: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtMetroUn  totals))))
      div_ [id_ "undockings"] (showth allUndockings)
    div_ $ do
      div_ [class_ "tooltip"] $ do
        label_ [ for_ "dockings"
               , class_ "tooltip"
               ] (h3_ "Trips Ended")
        div_ [class_ "tooltip-bottom"] $ do -- Tooltip content
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Iconic: "   <> span_ [class_ "pure-u-1-2"] (showth (abs (dtIconicDk totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Boost: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtBoostDk  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "E-Fit: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtEfitDk   totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "E-Fit G5: " <> span_ [class_ "pure-u-1-2"] (showth (abs (dtEfitG5Dk totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "CHLOE: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtChloeDk  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Cosmo: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtCosmoDk  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Astro: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtAstroDk  totals))))
          p_ [class_ "pure-g"] (b_ [class_ "pure-u-1-2"] "Metro: "    <> span_ [class_ "pure-u-1-2"] (showth (abs (dtMetroDk  totals))))
        div_ [id_ "dockings"] (showth allDockings)
    where
      !totals = case params of
        DockingHeader evs     -> sumDockingEvents evs
        DockingHeaderTotals t -> t
      allUndockings = abs
        ( dtBoostUn totals + dtIconicUn totals + dtEfitUn totals + dtEfitG5Un totals
        + dtChloeUn totals + dtCosmoUn totals + dtAstroUn totals + dtMetroUn totals
        + dtMetroBaseUn totals + dtMetroConnectedUn totals
        )
      allDockings = abs
        ( dtBoostDk totals + dtIconicDk totals + dtEfitDk totals + dtEfitG5Dk totals
        + dtChloeDk totals + dtCosmoDk totals + dtAstroDk totals + dtMetroDk totals
        + dtMetroBaseDk totals + dtMetroConnectedDk totals
        )
