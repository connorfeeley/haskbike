{-# LANGUAGE DataKinds #-}

-- | Interactive GHCi runners and curated debug re-exports.
--
-- Launch with @just repl@ (or @cabal repl haskbike-repl@).
--
-- One-shot usage (creates and closes a connection pool per call):
--
-- >>> runReplDebug "haskbike" queryDisabledDocks
-- >>> runPgDebug "haskbike" (runSelectReturningList $ select $ statusWithInvalidInfo someTime)
-- >>> runGbfs (unsafeQuery stationStatus)
--
-- Session usage (reuses a single connection pool and TLS manager):
--
-- >>> s <- openDefaultRepl
-- >>> withReplDebug s queryDisabledDocks
-- >>> closeRepl s
module Haskbike.REPL
     ( -- * Effect stack and session handle
       ReplEffects
     , ReplLogMode (..)
     , ReplSession (..)
     , closeRepl
     , openDefaultRepl
     , openRepl
     , openReplWithPool
       -- * Session runners
     , withRepl
     , withReplDebug
     , withReplEither
     , withReplSilent
     , withReplWith
       -- * One-shot runners
     , runGbfs
     , runGbfsDebug
     , runPg
     , runPgDebug
     , runRepl
     , runReplDebug
     , runReplSilent
       -- * Curated re-exports for GHCi convenience
     , module Haskbike.REPL.Client
     , module Haskbike.REPL.Database
     , module Haskbike.REPL.Maintenance
     , module Haskbike.REPL.Oddities
     , Severity (..)
     , pPrintCompact
     , requestStationDataConcurrently
     , withPostgres
     , withPostgresTransaction
     ) where

import           Control.Exception            ( bracket, throwIO )

import           Data.Maybe                   ( fromMaybe )
import           Data.Pool                    ( Pool, destroyAllResources )
import           Data.Time                    ( TimeZone, getCurrentTimeZone )

import           Database.Beam.Postgres       ( Connection, Pg )

import           Effectful
import           Effectful.Concurrent         ( Concurrent, runConcurrent )
import           Effectful.Error.Static       ( Error, runErrorNoCallStack )
import           Effectful.Reader.Static      ( Reader, runReader )

import           Haskbike.API.BikeShare       ( bikeshareBaseUrl )
import           Haskbike.CLI.Query           ( requestStationDataConcurrently )
import           Haskbike.Database.Connection ( mkDatabaseConnectionPool, mkDbConnectInfo )
import           Haskbike.Effects.Database    ( Database, runDatabase, withPostgres, withPostgresTransaction )
import           Haskbike.Effects.GbfsClient  ( GbfsClient, runGbfsClient )
import           Haskbike.Effects.Log         ( Log, Severity (..), mkLogAction, runLogColog, runLogSilent )
import           Haskbike.REPL.Client
import           Haskbike.REPL.Database
import           Haskbike.REPL.Maintenance
import           Haskbike.REPL.Oddities
import           Haskbike.ServerConfig        ( ServerConfig, defaultServerConfig )

import           Network.HTTP.Client          ( Manager, newManager )
import           Network.HTTP.Client.TLS      ( tlsManagerSettings )

import qualified Servant                      as S

import           System.Environment           ( lookupEnv )

import           Text.Pretty.Simple.Extras    ( pPrintCompact )


-- | Superset effect stack covering DB, GBFS client, server handlers, and CLI helpers.
-- Any function polymorphic in @es@ using a subset of these effects runs directly under this stack.
type ReplEffects =
  '[ Error S.ServerError
   , Reader ServerConfig
   , Reader TimeZone
   , GbfsClient
   , Database
   , Log
   , Concurrent
   , IOE
   ]

-- | Logging configuration for a REPL run.
data ReplLogMode
  = ReplSilent
  | ReplLog !Severity !Bool -- ^ Minimum log severity and whether to log SQL queries.
  deriving (Eq, Show)

-- | Reusable resources for an interactive GHCi session.
data ReplSession = ReplSession
  { replPool         :: !(Pool Connection)
  , replManager      :: !Manager
  , replTimeZone     :: !TimeZone
  , replServerConfig :: !ServerConfig
  }

-- | Open a REPL session connected to the given database name.
openRepl :: String -> IO ReplSession
openRepl dbName = do
  pool <- mkDbConnectInfo dbName >>= mkDatabaseConnectionPool
  openReplWithPool pool

-- | Open a REPL session using @HASKBIKE_DBNAME@ if set, otherwise @"haskbike"@.
openDefaultRepl :: IO ReplSession
openDefaultRepl = do
  dbName <- fromMaybe "haskbike" <$> lookupEnv "HASKBIKE_DBNAME"
  openRepl dbName

-- | Open a REPL session backed by an existing connection pool.
openReplWithPool :: Pool Connection -> IO ReplSession
openReplWithPool pool = do
  manager   <- newManager tlsManagerSettings
  tz        <- getCurrentTimeZone
  serverCfg <- defaultServerConfig
  pure ReplSession
    { replPool         = pool
    , replManager      = manager
    , replTimeZone     = tz
    , replServerConfig = serverCfg
    }

-- | Destroy all pooled database connections held by a 'ReplSession'.
closeRepl :: ReplSession -> IO ()
closeRepl = destroyAllResources . replPool

-- | Run an effectful computation against a 'ReplSession', returning any Servant 'S.ServerError' explicitly.
withReplEither :: ReplSession -> ReplLogMode -> Eff ReplEffects a -> IO (Either S.ServerError a)
withReplEither session logMode action =
  runEff
    . runConcurrent
    . interpretLog
    . runDatabase logSql (replPool session)
    . runGbfsClient (replManager session) bikeshareBaseUrl
    . runReader (replTimeZone session)
    . runReader (replServerConfig session)
    $ runErrorNoCallStack @S.ServerError action
  where
    (interpretLog, logSql) = case logMode of
      ReplSilent         -> (runLogSilent, False)
      ReplLog sev sqlLog -> (runLogColog (mkLogAction sev True), sqlLog)

-- | Run an effectful computation against a 'ReplSession', throwing any 'S.ServerError' in 'IO'.
withReplWith :: ReplSession -> ReplLogMode -> Eff ReplEffects a -> IO a
withReplWith session logMode action =
  withReplEither session logMode action >>= either throwIO pure

-- | Run with 'Info' logging and SQL logging disabled.
withRepl :: ReplSession -> Eff ReplEffects a -> IO a
withRepl session = withReplWith session (ReplLog Info False)

-- | Run with 'Debug' logging and SQL logging enabled.
withReplDebug :: ReplSession -> Eff ReplEffects a -> IO a
withReplDebug session = withReplWith session (ReplLog Debug True)

-- | Run with all log output suppressed.
withReplSilent :: ReplSession -> Eff ReplEffects a -> IO a
withReplSilent session = withReplWith session ReplSilent

-- | One-shot runner with 'Info' logging. Opens and closes its own connection pool.
runRepl :: String -> Eff ReplEffects a -> IO a
runRepl dbName action = bracket (openRepl dbName) closeRepl (`withRepl` action)

-- | One-shot runner with 'Debug' and SQL logging. Opens and closes its own connection pool.
runReplDebug :: String -> Eff ReplEffects a -> IO a
runReplDebug dbName action = bracket (openRepl dbName) closeRepl (`withReplDebug` action)

-- | One-shot runner with all log output suppressed. Opens and closes its own connection pool.
runReplSilent :: String -> Eff ReplEffects a -> IO a
runReplSilent dbName action = bracket (openRepl dbName) closeRepl (`withReplSilent` action)

-- | Run a Beam 'Pg' action directly with 'Info' logging.
runPg :: String -> Pg a -> IO a
runPg dbName = runRepl dbName . withPostgres

-- | Run a Beam 'Pg' action directly with 'Debug' and SQL logging.
runPgDebug :: String -> Pg a -> IO a
runPgDebug dbName = runReplDebug dbName . withPostgres

-- | Run a GBFS client action with 'Info' logging and no Postgres connection.
runGbfs :: Eff '[GbfsClient, Log, Concurrent, IOE] a -> IO a
runGbfs = runGbfsWith Info

-- | Run a GBFS client action with 'Debug' logging and no Postgres connection.
runGbfsDebug :: Eff '[GbfsClient, Log, Concurrent, IOE] a -> IO a
runGbfsDebug = runGbfsWith Debug

runGbfsWith :: Severity -> Eff '[GbfsClient, Log, Concurrent, IOE] a -> IO a
runGbfsWith sev action = do
  manager <- newManager tlsManagerSettings
  runEff
    . runConcurrent
    . runLogColog (mkLogAction sev True)
    . runGbfsClient manager bikeshareBaseUrl
    $ action
