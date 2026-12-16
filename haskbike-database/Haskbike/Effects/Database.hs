{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE TypeFamilies #-}

module Haskbike.Effects.Database
     ( Database (..)
     , runDatabase
     , withDbConnection
     , withPostgres
     , withPostgresTransaction
     ) where

import           Control.Exception                      ( throwIO, try )
import           Control.Monad                          ( forM_ )

import           Data.IORef                             ( atomicModifyIORef', newIORef, readIORef )
import           Data.Pool                              ( Pool, withResource )
import qualified Data.Text                              as T

import           Database.Beam.Postgres                 ( Connection, Pg, SqlError, runBeamPostgres,
                                                          runBeamPostgresDebug )
import           Database.PostgreSQL.Simple.Transaction ( withTransaction )

import           Effectful
import           Effectful.Dispatch.Dynamic             ( interpret, send )

import           GHC.Clock                              ( getMonotonicTime )

import           Haskbike.Effects.Log                   ( Log, logDebug, logException )

import           Text.Printf                            ( printf )


data Database :: Effect where
  RunPg            :: Pg a -> Database m a
  RunPgTransaction :: Pg a -> Database m a
  WithConnection   :: (Connection -> IO a) -> Database m a

type instance DispatchOf Database = 'Dynamic

withPostgres :: Database :> es => Pg a  -> Eff es a
withPostgres = send . RunPg

withPostgresTransaction :: Database :> es => Pg a  -> Eff es a
withPostgresTransaction = send . RunPgTransaction

withDbConnection :: Database :> es => (Connection -> IO a) -> Eff es a
withDbConnection = send . WithConnection

runDatabase :: (IOE :> es, Log :> es)
            => Bool
            -> Pool Connection
            -> Eff (Database : es) a
            -> Eff es a

runDatabase logDb pool = interpret $ \_ -> \case
  RunPg pg -> runPgWithLogging logDb pool (\runner conn -> runner conn pg)
  RunPgTransaction pg -> runPgWithLogging logDb pool (\runner conn -> withTransaction conn (runner conn pg))
  WithConnection f -> liftIO (withResource pool f)

runPgWithLogging :: (IOE :> es, Log :> es)
                 => Bool
                 -> Pool Connection
                 -> ((Connection -> Pg a -> IO a) -> Connection -> IO a)
                 -> Eff es a
runPgWithLogging logDb pool exec = do
  (runner, finalize) <- prepareSqlLoggerEff logDb
  res <- liftIO $ try @SqlError $ withResource pool (exec runner)
  finalize
  case res of
    Left err -> do
      logException err
      liftIO (throwIO err)
    Right result -> pure result

prepareSqlLoggerEff :: (IOE :> es, Log :> es)
                    => Bool
                    -> Eff es (Connection -> Pg a -> IO a, Eff es ())
prepareSqlLoggerEff False = pure (runBeamPostgres, pure ())
prepareSqlLoggerEff True  = do
  stmtsRef <- liftIO $ newIORef ([] :: [String])
  startRef <- liftIO $ newIORef (0 :: Double)
  let runner conn pg = do
        t0 <- getMonotonicTime
        atomicModifyIORef' startRef (const (t0, ()))
        runBeamPostgresDebug
          (\sql -> atomicModifyIORef' stmtsRef (\xs -> (sql : xs, ())))
          conn pg
      finalize = do
        t1       <- liftIO getMonotonicTime
        t0       <- liftIO $ readIORef startRef
        captured <- liftIO $ reverse <$> readIORef stmtsRef
        forM_ captured $ \sql -> logDebug ("[sql] " <> T.pack sql)
        let elapsedMs :: Double
            elapsedMs = (t1 - t0) * 1000
        logDebug $ "[sql] block finished in "
                <> T.pack (printf "%.2f ms" elapsedMs)
                <> " (" <> T.pack (show (length captured)) <> " stmt(s))"
  pure (runner, finalize)
