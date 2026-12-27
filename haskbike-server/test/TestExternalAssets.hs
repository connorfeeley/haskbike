module TestExternalAssets
     ( tests
     ) where

import qualified Data.Text                      as T
import qualified Data.Text.Lazy                 as LT

import           Haskbike.Server.API.Static     ( staticApiLink )
import           Haskbike.Server.ExternalAssets
import           Haskbike.Server.Page.Utils     ( makeHeadElements )

import           Lucid                          ( Html, renderText )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "ExternalAssets"
  [ goatCounterAssetsTests
  , goatCounterHeadTests
  ]


goatCounterCdnUrl, goatCounterVendoredUrl, expectedGoatCounterIntegrity :: T.Text
goatCounterCdnUrl = "https://stats.bikes.cfeeley.org/count.js"
goatCounterVendoredUrl = "/static/count.js"
expectedGoatCounterIntegrity = "sha384-ibA+WLRCY3W4rrf/Qi6Z02iu3FWDJOW41oKXAKzGUka17bnDTswba03X3emshpZS"


renderHead :: ExternalAssetLocation -> T.Text
renderHead location = LT.toStrict (renderText (makeHeadElements location "/static" :: Html ()))

goatCounterScriptAttrs :: T.Text -> Maybe T.Text
goatCounterScriptAttrs html =
  case filter ("count.js" `T.isInfixOf`)
         . map (T.takeWhile (/= '>'))
         . drop 1
         . T.splitOn "<script"
         $ html of
    [attrs] -> Just attrs
    _       -> Nothing

assertContains :: T.Text -> T.Text -> Assertion
assertContains needle haystack =
  assertBool
    ("Expected " <> show needle <> " in:\n" <> T.unpack haystack)
    (needle `T.isInfixOf` haystack)

assertNotContains :: T.Text -> T.Text -> Assertion
assertNotContains needle haystack =
  assertBool
    ("Expected " <> show needle <> " to be absent from:\n" <> T.unpack haystack)
    (not (needle `T.isInfixOf` haystack))


goatCounterAssetsTests :: TestTree
goatCounterAssetsTests = testGroup "GoatCounter external assets"
  [ testCase "CDN URL remains the floating stats URL without integrity" $ do
      getAssetUrl @GoatCounterAnalytics ExternalAssetCDN @?= goatCounterCdnUrl
      getAssetIntegrity @GoatCounterAnalytics ExternalAssetCDN @?= ""

  , testCase "vendored URL uses the static route and retains the release SRI hash" $ do
      getAssetUrl @GoatCounterAnalytics (ExternalAssetVendored staticApiLink) @?= goatCounterVendoredUrl
      getAssetIntegrity @GoatCounterAnalytics (ExternalAssetVendored staticApiLink)
        @?= expectedGoatCounterIntegrity
  ]


goatCounterHeadTests :: TestTree
goatCounterHeadTests = testGroup "GoatCounter head rendering"
  [ testCase "CDN head renders the floating script without an integrity attribute" $ do
      case goatCounterScriptAttrs (renderHead ExternalAssetCDN) of
        Nothing -> assertFailure "Expected exactly one GoatCounter script tag in CDN head"
        Just attrs -> do
          assertContains ("src=\"" <> goatCounterCdnUrl <> "\"") attrs
          assertNotContains "integrity=" attrs

  , testCase "vendored head renders /static/count.js with the expected integrity attribute" $ do
      case goatCounterScriptAttrs (renderHead (ExternalAssetVendored staticApiLink)) of
        Nothing -> assertFailure "Expected exactly one GoatCounter script tag in vendored head"
        Just attrs -> do
          assertContains ("src=\"" <> goatCounterVendoredUrl <> "\"") attrs
          assertContains ("integrity=\"" <> expectedGoatCounterIntegrity <> "\"") attrs
  ]
