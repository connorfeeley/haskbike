-- |

module Haskbike.Server.Components.ChargingHeader
     ( ChargingHeader (..)
     , sumTuples
     ) where

import           Control.Lens

import           Data.Int                                    ( Int32 )
import           Data.List                                   ( foldl' )

import           Haskbike.Database.Tables.StationInformation ( StationInformation )
import           Haskbike.Server.Page.Utils

import           Lucid


-- Per-row tuple: (StationInformation, totalDisabledChange, EFit, EFitG5, Cosmo, Astro, Metro).
data ChargingHeader where
  ChargingHeader       :: { unChargingEvents :: [(StationInformation, Int32, Int32, Int32, Int32, Int32, Int32)] } -> ChargingHeader
  ChargingHeaderTotals :: !(Int32, Int32, Int32, Int32, Int32, Int32) -> ChargingHeader

instance ToHtml ChargingHeader where
  toHtmlRaw = toHtml
  toHtml params =
    div_ (do
      div_ [class_ "tooltip"] $ do
        label_ [for_ "charging-count"] (h3_ "Bikes Charged")
        div_ [class_ "tooltip-bottom"] $ do -- Tooltip content
          p_ [class_ "pure-g"] $ b_ [class_ "pure-u-1-2"] "E-Fit: "    <> span_ [class_ "pure-u-1-2"] (showth (params' ^. _2))
          p_ [class_ "pure-g"] $ b_ [class_ "pure-u-1-2"] "E-Fit G5: " <> span_ [class_ "pure-u-1-2"] (showth (params' ^. _3))
          p_ [class_ "pure-g"] $ b_ [class_ "pure-u-1-2"] "Cosmo: "    <> span_ [class_ "pure-u-1-2"] (showth (params' ^. _4))
          p_ [class_ "pure-g"] $ b_ [class_ "pure-u-1-2"] "Astro: "    <> span_ [class_ "pure-u-1-2"] (showth (params' ^. _5))
          p_ [class_ "pure-g"] $ b_ [class_ "pure-u-1-2"] "Metro: "    <> span_ [class_ "pure-u-1-2"] (showth (params' ^. _6))
      div_ [id_ "charging-count"] (showth (abs (params' ^. _1))))
    where !params' = case params of
            ChargingHeader evs     -> sumTuples evs
            ChargingHeaderTotals t -> t

data StrictTuple6 a = StrictTuple6 !a !a !a !a !a !a

sumTuples :: Num a => [(b, a, a, a, a, a, a)] -> (a, a, a, a, a, a)
sumTuples xs =
  let StrictTuple6 a b c d e f = foldl' step (StrictTuple6 0 0 0 0 0 0) xs
  in (a, b, c, d, e, f)
  where
    step (StrictTuple6 a2 b2 c2 d2 e2 f2) (_, a1, b1, c1, d1, e1, f1) =
      StrictTuple6 (a1 + a2) (b1 + b2) (c1 + c2) (d1 + d2) (e1 + e2) (f1 + f2)
