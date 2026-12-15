module Main
     ( main
     ) where

import           Control.Exception            ( bracket )

import           Data.Time                    ( UTCTime (..), fromGregorian, midnight, timeOfDayToTime )

import           Database.Beam                ( runSelectReturningList, select )
import qualified Database.Postgres.Temp       as Temp
import           Database.PostgreSQL.Simple   ( connectPostgreSQL )

import           Effectful                    ( Eff )
import           Effectful.Error.Static       ( throwError )

import           Haskbike.Database.BikeShare  ( migrateDB )
import           Haskbike.Database.Connection ( mkDatabaseConnectionPoolFrom )
import           Haskbike.REPL

import qualified Servant                      as S

import           Test.Tasty
import           Test.Tasty.HUnit


main :: IO ()
main = defaultMain $ testGroup "haskbike-repl tests"
  [ testCase "ReplSession runs DB queries, maintenance queries, and catches ServerError" testReplSession
  ]

testReplSession :: IO ()
testReplSession = do
  res <- Temp.with $ \db -> do
    pool <- mkDatabaseConnectionPoolFrom connectPostgreSQL (Temp.toConnectionString db)
    bracket (openReplWithPool pool) closeRepl $ \session -> do
      withReplSilent session migrateDB

      disabled <- withReplSilent session queryDisabledDocks
      assertEqual "Empty DB has no disabled docks" [] disabled

      invalid <- withReplSilent session . withPostgres . runSelectReturningList . select $
        statusWithInvalidInfo (UTCTime (fromGregorian 2024 01 01) (timeOfDayToTime midnight))
      assertEqual "Empty DB has no invalid status rows" 0 (length invalid)

      errRes <- withReplEither session ReplSilent (throwError S.err404 :: Eff ReplEffects ())
      case errRes of
        Left err -> assertEqual "Returns ServerError 404" 404 (S.errHTTPCode err)
        Right () -> assertFailure "Expected Left err404"
  case res of
    Left startErr -> assertFailure ("tmp-postgres failed to start: " <> show startErr)
    Right ()      -> pure ()
