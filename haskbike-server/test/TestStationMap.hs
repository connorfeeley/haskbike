-- | Pure unit tests for Leaflet external assets and StationMapPage HTML rendering.

module TestStationMap
     ( tests
     ) where

import qualified Data.Text                            as T
import qualified Data.Text.Lazy                       as LT
import           Data.Time                            ( LocalTime (..), TimeOfDay (..), fromGregorian )

import           Haskbike.Server.API.Static           ( staticApiLink )
import           Haskbike.Server.Classes              ( ToHtmlComponents (toHead) )
import           Haskbike.Server.ExternalAssets
import           Haskbike.Server.Page.StationMap      ( StationMapPage (..) )
import           Haskbike.Server.Routes.Data          ( DataAPI (stationListData) )
import           Haskbike.Server.Routes.Visualization ( VisualizationAPI (visualization),
                                                        VisualizationRoutesAPI (pageForStation),
                                                        visualizationRoutesLinks )

import           Lucid                                ( Html, ToHtml (toHtml), renderText )

import           Servant.Links                        ( fieldLink )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "StationMap"
  [ leafletAssetsTests
  , stationMapPageTests
  ]


-- * Helpers

mkStationMapPage :: Maybe Int -> Maybe LocalTime -> StationMapPage
mkStationMapPage selectedId endTime =
  StationMapPage
    { _stationMapSelectedId     = selectedId
    , _stationMapEndTime        = endTime
    , _stationMapDataLink       = fieldLink stationListData endTime
    , _stationMapStatusBaseLink = pageForStation (visualization visualizationRoutesLinks) Nothing Nothing Nothing
    }

renderStrict :: Html () -> T.Text
renderStrict = LT.toStrict . renderText

assertContains :: T.Text -> T.Text -> Assertion
assertContains needle haystack =
  assertBool
    ("Expected rendered HTML to contain " <> show needle <> ", got:\n" <> T.unpack haystack)
    (needle `T.isInfixOf` haystack)

assertNotContains :: T.Text -> T.Text -> Assertion
assertNotContains needle haystack =
  assertBool
    ("Expected rendered HTML NOT to contain " <> show needle <> ", got:\n" <> T.unpack haystack)
    (not (needle `T.isInfixOf` haystack))

assertValidSha384 :: T.Text -> Assertion
assertValidSha384 hash = do
  assertBool ("Expected sha384- prefix, got: " <> T.unpack hash) ("sha384-" `T.isPrefixOf` hash)
  assertBool ("Expected non-empty sha384 digest, got: " <> T.unpack hash) (T.length hash > T.length "sha384-")


-- * ExternalAssets tests

leafletAssetsTests :: TestTree
leafletAssetsTests = testGroup "Leaflet external assets"
  [ testCase "LeafletJS CDN and vendored URLs" $ do
      getAssetUrl @LeafletJS ExternalAssetCDN
        @?= "https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.js"
      getAssetUrl @LeafletJS (ExternalAssetVendored staticApiLink)
        @?= "/static/js/leaflet/leaflet.js"

  , testCase "LeafletCss CDN and vendored URLs" $ do
      getAssetUrl @LeafletCss ExternalAssetCDN
        @?= "https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.css"
      getAssetUrl @LeafletCss (ExternalAssetVendored staticApiLink)
        @?= "/static/css/leaflet/leaflet.css"

  , testCase "LeafletJS has matching non-empty sha384 integrity for CDN and vendored" $ do
      let cdnHash      = getAssetIntegrity @LeafletJS ExternalAssetCDN
          vendoredHash = getAssetIntegrity @LeafletJS (ExternalAssetVendored staticApiLink)
      assertValidSha384 cdnHash
      assertValidSha384 vendoredHash
      vendoredHash @?= cdnHash

  , testCase "LeafletCss has matching non-empty sha384 integrity for CDN and vendored" $ do
      let cdnHash      = getAssetIntegrity @LeafletCss ExternalAssetCDN
          vendoredHash = getAssetIntegrity @LeafletCss (ExternalAssetVendored staticApiLink)
      assertValidSha384 cdnHash
      assertValidSha384 vendoredHash
      vendoredHash @?= cdnHash
  ]


-- * StationMapPage rendering tests

stationMapPageTests :: TestTree
stationMapPageTests = testGroup "StationMapPage HTML rendering"
  [ testCase "Default page renders map canvas, controls, legend, and omits optional data attrs" $ do
      let html = renderStrict (toHtml (mkStationMapPage Nothing Nothing))
      assertContains "id=\"station-map\"" html
      assertContains "data-stations-url=\"/data/station-list\"" html
      assertContains "data-station-status-base=\"/visualization/station-status\"" html
      assertContains "id=\"station-map-search\"" html
      assertContains "type=\"radio\"" html
      assertContains "value=\"all\"" html
      assertContains "value=\"charging\"" html
      assertContains "value=\"regular\"" html
      assertContains "id=\"station-map-legend\"" html
      assertNotContains "data-selected-station-id" html
      assertNotContains "data-end-time" html

  , testCase "Page with selected station ID and end time renders data attributes and time query" $ do
      let sampleTime = LocalTime (fromGregorian 2025 5 1) (TimeOfDay 12 30 0)
          html       = renderStrict (toHtml (mkStationMapPage (Just 7001) (Just sampleTime)))
      assertContains "data-selected-station-id=\"7001\"" html
      assertContains "data-end-time=\"2025-05-01T12:30:00\"" html
      assertContains "data-stations-url=\"/data/station-list?time=" html

  , testCase "toHead with ExternalAssetCDN includes CDN Leaflet assets with SRI and app assets" $ do
      let page = mkStationMapPage Nothing Nothing
          headHtml = renderStrict (toHead ExternalAssetCDN page)
          jsHash   = getAssetIntegrity @LeafletJS ExternalAssetCDN
          cssHash  = getAssetIntegrity @LeafletCss ExternalAssetCDN
      assertContains "https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.js" headHtml
      assertContains "https://cdn.jsdelivr.net/npm/leaflet@1.9.4/dist/leaflet.css" headHtml
      assertContains ("integrity=\"" <> jsHash <> "\"") headHtml
      assertContains ("integrity=\"" <> cssHash <> "\"") headHtml
      assertContains "integrity=\"sha384-" headHtml
      assertContains "/static/js/station-map.js" headHtml
      assertContains "/static/css/station-map.css" headHtml

  , testCase "toHead with ExternalAssetVendored includes vendored Leaflet assets with SRI" $ do
      let page     = mkStationMapPage Nothing Nothing
          vendored = ExternalAssetVendored staticApiLink
          headHtml = renderStrict (toHead vendored page)
          jsHash   = getAssetIntegrity @LeafletJS vendored
          cssHash  = getAssetIntegrity @LeafletCss vendored
      assertContains "/static/js/leaflet/leaflet.js" headHtml
      assertContains "/static/css/leaflet/leaflet.css" headHtml
      assertContains ("integrity=\"" <> jsHash <> "\"") headHtml
      assertContains ("integrity=\"" <> cssHash <> "\"") headHtml
      assertContains "integrity=\"sha384-" headHtml
      assertNotContains "cdn.jsdelivr.net" headHtml
      assertContains "/static/js/station-map.js" headHtml
      assertContains "/static/css/station-map.css" headHtml
  ]
