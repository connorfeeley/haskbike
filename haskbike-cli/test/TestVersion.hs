module TestVersion
     ( tests
     ) where

import qualified Data.Text            as T

import           Haskbike.CLI.Options ( Command (..), Options (..), parseOptions )
import           Haskbike.Version     ( formatGitVersion, getCabalVersion, getGitVersion )

import           Options.Applicative

import           System.Exit          ( ExitCode (..) )

import           Test.Tasty
import           Test.Tasty.HUnit


tests :: TestTree
tests = testGroup "Version tests"
  [ testCase "git version uses one space when clean" $
      formatGitVersion "v5.2.0" commitDate False @?= "v5.2.0 " <> commitDate
  , testCase "git version keeps date when dirty" $
      formatGitVersion "v5.2.0" commitDate True @?= "v5.2.0 (dirty) " <> commitDate
  , testCase "--version prints version without command" $
      assertVersionParse ["--version"]
  , testCase "--version poll prints version without polling" $
      assertVersionParse ["--version", "poll"]
  , testCase "-V prints version without command" $
      assertVersionParse ["-V"]
  , testCase "normal command parses" $
      case execParserPure defaultPrefs (info parseOptions mempty) ["poll"] of
        Success options -> case optCommand options of
          Poll _ -> pure ()
          other  -> assertFailure ("expected poll command, got " <> show other)
        Failure failure -> assertFailure (fst (renderFailure failure "haskbike"))
        CompletionInvoked _ -> assertFailure "expected a parse result, got a completion request"
  , testCase "missing command fails" $
      case execParserPure defaultPrefs (info parseOptions mempty) [] of
        Failure failure -> do
          let (_, exitCode) = renderFailure failure "haskbike"
          exitCode @?= ExitFailure 1
        Success _ -> assertFailure "expected missing command to fail"
        CompletionInvoked _ -> assertFailure "expected a parse result, got a completion request"
  ]
  where
    commitDate = "Sun Dec 27 09:00:00 2026 -0500"

assertVersionParse :: [String] -> IO ()
assertVersionParse args =
  case execParserPure defaultPrefs (info parseOptions mempty) args of
    Failure failure -> do
      let (message, exitCode) = renderFailure failure "haskbike"
          expected = T.unpack $ "Version: " <> getCabalVersion <> "\nGit revision: " <> getGitVersion
      message @?= expected
      exitCode @?= ExitSuccess
    Success options -> assertFailure ("expected version output, got " <> show options)
    CompletionInvoked _ -> assertFailure "expected a parse result, got a completion request"
