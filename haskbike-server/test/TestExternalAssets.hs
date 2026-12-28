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

import           System.Directory               ( doesDirectoryExist, doesFileExist, getCurrentDirectory )
import           System.Environment             ( lookupEnv )
import           System.FilePath                ( takeDirectory, (</>) )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "ExternalAssets"
  [ goatCounterAssetsTests
  , goatCounterHeadTests
  , htmxVendoredAssetsTests
  , htmxHeadTests
  , staticFilesRootTests
  ]


goatCounterCdnUrl, goatCounterVendoredUrl, expectedGoatCounterIntegrity :: T.Text
goatCounterCdnUrl = "https://stats.bikes.cfeeley.org/count.js"
goatCounterVendoredUrl = "/static/count.js"
expectedGoatCounterIntegrity = "sha384-ibA+WLRCY3W4rrf/Qi6Z02iu3FWDJOW41oKXAKzGUka17bnDTswba03X3emshpZS"


renderHead :: ExternalAssetLocation -> T.Text
renderHead location = LT.toStrict (renderText (makeHeadElements location "/static" :: Html ()))

scriptAttrsBySrc :: T.Text -> T.Text -> Maybe T.Text
scriptAttrsBySrc src html =
  case filter (("src=\"" <> src <> "\"") `T.isInfixOf`)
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
      case scriptAttrsBySrc goatCounterCdnUrl (renderHead ExternalAssetCDN) of
        Nothing -> assertFailure "Expected exactly one GoatCounter script tag in CDN head"
        Just attrs -> do
          assertContains ("src=\"" <> goatCounterCdnUrl <> "\"") attrs
          assertNotContains "integrity=" attrs

  , testCase "vendored head renders /static/count.js with the expected integrity attribute" $ do
      case scriptAttrsBySrc goatCounterVendoredUrl (renderHead (ExternalAssetVendored staticApiLink)) of
        Nothing -> assertFailure "Expected exactly one GoatCounter script tag in vendored head"
        Just attrs -> do
          assertContains ("src=\"" <> goatCounterVendoredUrl <> "\"") attrs
          assertContains ("integrity=\"" <> expectedGoatCounterIntegrity <> "\"") attrs
  ]


resolveStaticFilesRoot :: Maybe FilePath -> IO FilePath -> IO FilePath
resolveStaticFilesRoot (Just root) _ | not (null root) = pure root
resolveStaticFilesRoot _ discover = discover


staticFilesRoot :: IO FilePath
staticFilesRoot = do
  configured <- lookupEnv "HASKBIKE_STATIC_FILES"
  resolveStaticFilesRoot configured (findStaticFilesRoot =<< getCurrentDirectory)


findStaticFilesRoot :: FilePath -> IO FilePath
findStaticFilesRoot startDir = go startDir
  where
    go directory = do
      let candidate = directory </> "static-files"
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          atRepoRoot <- doesFileExist (directory </> "cabal.project")
          if parent == directory || atRepoRoot
            then ioError (userError ("Could not find static-files directory from " <> startDir))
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


assertRenderedScriptIntegrity :: ExternalAssetLocation -> T.Text -> T.Text -> Assertion
assertRenderedScriptIntegrity location url expectedIntegrity = do
  let html = renderHead location
  case scriptAttrsBySrc url html of
    Nothing -> assertFailure ("Expected exactly one script tag for " <> T.unpack url <> " in head:\n" <> T.unpack html)
    Just attrs -> assertContains ("integrity=\"" <> expectedIntegrity <> "\"") attrs


htmxHeadTests :: TestTree
htmxHeadTests = testGroup "HTMX head rendering"
  [ testCase "vendored HTMX script tag carries the served file's integrity" $ do
      let location = ExternalAssetVendored staticApiLink
          url = getAssetUrl @HTMX location
      root <- staticFilesRoot
      path <- vendoredStaticPath root url
      expected <- sha384Integrity path
      assertRenderedScriptIntegrity location url expected

  , testCase "vendored client-side-templates script tag carries the served file's integrity" $ do
      let location = ExternalAssetVendored staticApiLink
          url = getAssetUrl @HTMXExtClientSideTemplates location
      root <- staticFilesRoot
      path <- vendoredStaticPath root url
      expected <- sha384Integrity path
      assertRenderedScriptIntegrity location url expected
  ]


staticFilesRootTests :: TestTree
staticFilesRootTests = testGroup "Static files root selection"
  [ testCase "empty HASKBIKE_STATIC_FILES falls back to repository discovery" $ do
      fromEmpty <- resolveStaticFilesRoot (Just "") (pure "/repo/static-files")
      fromEmpty @?= "/repo/static-files"
      fromUnset <- resolveStaticFilesRoot Nothing (pure "/repo/static-files")
      fromUnset @?= "/repo/static-files"

  , testCase "non-empty HASKBIKE_STATIC_FILES bypasses repository discovery" $ do
      configured <- resolveStaticFilesRoot
        (Just "/configured/static-files")
        (ioError (userError "repository discovery should not run"))
      configured @?= "/configured/static-files"
  ]
