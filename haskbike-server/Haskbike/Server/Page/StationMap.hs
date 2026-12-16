{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Interactive station map page.

module Haskbike.Server.Page.StationMap
     ( StationMapPage (..)
     ) where

import qualified Data.Text                      as T
import           Data.Time                      ( LocalTime )

import           Haskbike.Server.Classes
import           Haskbike.Server.ExternalAssets
import           Haskbike.Server.Page.Utils     ( mkData_, stylesheet_ )
import           Haskbike.Server.Routes.Static

import           Lucid
import           Lucid.Base                     ( makeAttribute )

import           Servant                        ( Link, ToHttpApiData (toUrlPiece) )

import           TextShow                       ( showt )


data StationMapPage where
  StationMapPage ::
    { _stationMapSelectedId     :: Maybe Int
    , _stationMapEndTime        :: Maybe LocalTime
    , _stationMapDataLink       :: Link
    , _stationMapStatusBaseLink :: Link
    } -> StationMapPage

instance ToHtmlComponents StationMapPage where
  pageAnchor _ = "station-map"
  pageName   _ = "Station Map"

  toHead assts _ = do
    stylesheet_ (getAssetUrl @LeafletCss assts)
      [integrity_ (getAssetIntegrity @LeafletCss assts), crossorigin_ "anonymous"]
    stylesheet_ ("/" <> toUrlPiece (staticApi staticRoutesLinks) <> "/css/station-map.css") []
    script_
      [ src_ (getAssetUrl @LeafletJS assts)
      , integrity_ (getAssetIntegrity @LeafletJS assts)
      , crossorigin_ "anonymous"
      , defer_ mempty
      ]
      ("" :: T.Text)
    script_
      [ src_ ("/" <> toUrlPiece (staticApi staticRoutesLinks) <> "/js/station-map.js")
      , defer_ mempty
      ]
      ("" :: T.Text)

instance ToHtml StationMapPage where
  toHtmlRaw = toHtml
  toHtml params = do
    div_ [class_ "header station-map-header"] $
      h1_ [] (toHtml (pageTitle params))
    div_ [class_ "content station-map-content"] $ do
      div_ [class_ "station-map-toolbar"] $ do
        div_ [class_ "station-map-search-wrap"] $ do
          input_
            [ id_ "station-map-search"
            , class_ "pure-input-rounded station-map-search-input"
            , type_ "search"
            , placeholder_ "Search by station name, ID, or address..."
            , autocomplete_ "off"
            , makeAttribute "aria-label" "Search stations"
            ]
          ul_
            [ id_ "station-map-search-results"
            , class_ "station-map-search-results"
            , makeAttribute "role" "listbox"
            , makeAttribute "aria-label" "Matching stations"
            ]
            mempty
        div_
          [ class_ "station-map-filters"
          , makeAttribute "role" "radiogroup"
          , makeAttribute "aria-label" "Station type filter"
          ]
          $ do
            filterOption True  "all"      "All"
            filterOption False "charging" "Charging"
            filterOption False "regular"  "Regular"
        div_
          [ id_ "station-map-status"
          , class_ "station-map-status"
          , makeAttribute "aria-live" "polite"
          ]
          "Loading stations..."
      div_ [class_ "station-map-wrapper"] $ do
        div_ mapCanvasAttrs mempty
        div_
          [ id_ "station-map-legend"
          , class_ "station-map-legend"
          , makeAttribute "aria-label" "Station map legend"
          ]
          mempty
    where
      filterOption :: Monad m => Bool -> T.Text -> T.Text -> HtmlT m ()
      filterOption isChecked val labelText =
        label_ [class_ "station-map-filter-option"] $ do
          input_ $ [type_ "radio", name_ "station-map-type", value_ val] <> [checked_ | isChecked]
          span_ [] (toHtml labelText)

      mapCanvasAttrs :: [Attribute]
      mapCanvasAttrs =
        [ id_ "station-map"
        , class_ "station-map-canvas"
        , mkData_ "stations-url" ("/" <> toUrlPiece (_stationMapDataLink params))
        , mkData_ "station-status-base" ("/" <> toUrlPiece (_stationMapStatusBaseLink params))
        ]
          <> maybe [] (\sid -> [mkData_ "selected-station-id" (showt sid)]) (_stationMapSelectedId params)
          <> maybe [] (\t -> [mkData_ "end-time" (toUrlPiece t)]) (_stationMapEndTime params)
