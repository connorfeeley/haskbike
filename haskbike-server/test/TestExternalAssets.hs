module TestExternalAssets
     ( tests
     ) where

import qualified Crypto.Hash                    as CH

import qualified Data.ByteArray.Encoding        as BAE
import qualified Data.ByteString                as BS
import qualified Data.Text                      as T
import qualified Data.Text.Encoding             as TE
import qualified Data.Text.Lazy                 as LT

import           Haskbike.Server.API.Static     ( staticApiLink )
import           Haskbike.Server.ExternalAssets
import           Haskbike.Server.Page.Utils     ( makeHeadElements )

import           Lucid                          ( Html, renderText )

import           System.Directory               ( doesFileExist, getCurrentDirectory )
import           System.Environment             ( lookupEnv )
import           System.FilePath                ( takeDirectory, (</>) )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "ExternalAssets"
  [ goatCounterAssetsTests
  , goatCounterHeadTests
  , htmxVendoredAssetsTests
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


staticFilesRoot :: IO FilePath
staticFilesRoot = do
  configured <- lookupEnv "HASKBIKE_STATIC_FILES"
  case configured of
    Just root -> pure root
    Nothing   -> findStaticFilesRoot =<< getCurrentDirectory

findStaticFilesRoot :: FilePath -> IO FilePath
findStaticFilesRoot startDir = go startDir
  where
    go directory = do
      let candidate = directory </> "static-files"
      exists <- doesFileExist (candidate </> "js" </> "htmx" </> "htmx.min.js")
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          atRepoRoot <- doesFileExist (directory </> "cabal.project")
          if parent == directory || atRepoRoot
            then ioError (userError ("Could not find static-files/js/htmx/htmx.min.js from " <> startDir))
            else go parent

sha384Integrity :: FilePath -> IO T.Text
sha384Integrity path = do
  bytes <- BS.readFile path
  let digest  = CH.hash bytes :: CH.Digest CH.SHA384
      encoded = BAE.convertToBase BAE.Base64 digest
  pure ("sha384-" <> TE.decodeUtf8 encoded)

vendoredStaticPath :: FilePath -> T.Text -> IO FilePath
vendoredStaticPath root url =
  case T.stripPrefix "/static/" url of
    Just relative -> pure (root </> T.unpack relative)
    Nothing       -> ioError (userError ("Vendored asset URL does not start with /static/: " <> T.unpack url))

assertVendoredIntegrityMatchesFile :: T.Text -> T.Text -> Assertion
assertVendoredIntegrityMatchesFile url declaredIntegrity = do
  root <- staticFilesRoot
  path <- vendoredStaticPath root url
  fileIntegrity <- sha384Integrity path
  assertEqual ("Declared integrity for " <> T.unpack url <> " does not match " <> path)
    fileIntegrity
    declaredIntegrity

htmxVendoredAssetsTests :: TestTree
htmxVendoredAssetsTests = testGroup "HTMX vendored external assets"
  [ testCase "vendored HTMX integrity matches the SHA384 of the served file" $ do
      let location = ExternalAssetVendored staticApiLink
      assertVendoredIntegrityMatchesFile
        (getAssetUrl @HTMX location)
        (getAssetIntegrity @HTMX location)

  , testCase "vendored client-side-templates integrity matches the SHA384 of the served file" $ do
      let location = ExternalAssetVendored staticApiLink
      assertVendoredIntegrityMatchesFile
        (getAssetUrl @HTMXExtClientSideTemplates location)
        (getAssetIntegrity @HTMXExtClientSideTemplates location)
  ]
