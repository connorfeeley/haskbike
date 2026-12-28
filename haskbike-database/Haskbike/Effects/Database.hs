{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE TypeFamilies #-}

module Haskbike.Effects.Database
     ( Database (..)
     , runDatabase
     , withDbConnection
     , withPostgres
     , withPostgresTransaction
     ) where

import           Control.Exception          ( SomeException, displayException, mask, onException, throwIO, try )
import           Control.Monad              ( forM_, void, when )

import           Data.IORef                 ( atomicModifyIORef', newIORef, readIORef )
import           Data.Pool                  ( Pool, destroyAllResources, withResource )
import qualified Data.Text                  as T

import           Database.Beam.Postgres     ( Connection, Pg, runBeamPostgres, runBeamPostgresDebug )
import qualified Database.PostgreSQL.Simple as PG

import           Effectful
import           Effectful.Dispatch.Dynamic ( interpret, send )

import           GHC.Clock                  ( getMonotonicTime )

import           Haskbike.Database.Error    ( DbFailureKind (..), classifyDbException, shouldPurgePool )
import           Haskbike.Effects.Log       ( Log, logDebug, logException )

import           Text.Printf                ( printf )

import           UnliftIO.Exception         ( finally, tryAny )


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
  RunPgTransaction pg -> runPgWithLogging logDb pool (\runner conn -> withSafeTransaction conn (runner conn pg))
  WithConnection f -> runWithPoolPurge pool (withResource pool f)

-- Roll back on failure without letting a rollback error on a dropped socket mask the root cause.
withSafeTransaction :: Connection -> IO a -> IO a
withSafeTransaction conn act = mask $ \restore -> do
  PG.begin conn
  res <- restore act `onException` void (tryAny (PG.rollback conn))
  PG.commit conn
  pure res

runWithPoolPurge :: (IOE :> es, Log :> es)
                 => Pool Connection
                 -> IO a
                 -> Eff es a
runWithPoolPurge pool ioAct = do
  res <- liftIO $ try @SomeException ioAct
  case res of
    Right result -> pure result
    Left ex ->
      case classifyDbException ex of
        Nothing -> liftIO (throwIO ex)
        Just (DbTransient reason) -> do
          when (shouldPurgePool reason) (liftIO (destroyAllResources pool))
          logDebug ("Transient database error: " <> T.pack (displayException ex))
          liftIO (throwIO ex)
        Just (DbPermanent _) -> do
          logException ex
          liftIO (throwIO ex)

runPgWithLogging :: (IOE :> es, Log :> es)
                 => Bool
                 -> Pool Connection
                 -> ((Connection -> Pg a -> IO a) -> Connection -> IO a)
                 -> Eff es a
runPgWithLogging logDb pool exec = do
  (runner, finalize) <- prepareSqlLoggerEff logDb
  runWithPoolPurge pool (withResource pool (exec runner)) `finally` finalize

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
