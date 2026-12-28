-- |

module Haskbike.Database.Connection
     ( connectDbName
     , connectProductionDb
     , connectTestDb
     , connectWithTimeout
     , dbnameProduction
     , dbnameTest
     , defaultConnectTimeoutSecs
     , mkDatabaseConnectionPool
     , mkDatabaseConnectionPoolFrom
     , mkDbConnectInfo
     , mkDbParams
     ) where

import           Control.Monad              ( when )
import           Control.Monad.IO.Class     ( MonadIO (..) )

import qualified Data.ByteString.Char8      as BS8
import           Data.Maybe                 ( fromMaybe, isNothing )
import           Data.Pool                  ( Pool, defaultPoolConfig, newPool )
import           Data.String                ( IsString (..) )
import           Data.Word                  ( Word16 )

import           Database.Beam.Postgres     ( ConnectInfo (..), Connection, close, connect, connectPostgreSQL )
import           Database.PostgreSQL.Simple ( defaultConnectInfo, postgreSQLConnectionString )

import           GHC.Conc                   ( numCapabilities )

import           System.Environment         ( lookupEnv )

import           Text.Read                  ( readMaybe )


-- | The name of the production database.
dbnameProduction :: String
dbnameProduction = "haskbike"

-- | The name of the database to use for tests.
dbnameTest :: String
dbnameTest = "haskbike-test"

-- | Default timeout, in seconds, for establishing a PostgreSQL connection.
defaultConnectTimeoutSecs :: Int
defaultConnectTimeoutSecs = 10

-- | Connect with a bounded connect timeout and TCP keepalives so a silent network drop fails fast.
connectWithTimeout :: Int -> ConnectInfo -> IO Connection
connectWithTimeout timeoutSecs connInfo =
  connectPostgreSQL $
    postgreSQLConnectionString connInfo
      <> " connect_timeout=" <> BS8.pack (show timeoutSecs)
      <> " keepalives=1 keepalives_idle=10 keepalives_interval=5 keepalives_count=3"

-- | Establish a connection to the production database.
connectProductionDb :: IO Connection
connectProductionDb = mkDbConnectInfo dbnameProduction >>= connect

-- | Establish a connection to the testing database.
connectTestDb :: IO Connection
connectTestDb = mkDbConnectInfo dbnameTest >>= connect

-- | Establish a connection to the named database, using values from the HASKBIKE_{PGDBHOST,USERNAME,PASSWORD} environment variables.
connectDbName :: String -> String -> String -> String -> String -> IO Connection
connectDbName name host port username password = do
  -- Connect using a libpq connection string.
  -- https://www.postgresql.org/docs/9.5/static/libpq-connect.html#LIBPQ-CONNSTRING
  connectPostgreSQL $ fromString $
    host ++ " " ++
    port ++ " " ++
    username ++ " " ++
    password ++ " " ++
    " dbname=" ++ name ++
    " connect_timeout=10"


mkDbParams :: String -> IO (String, String, String, String, String)
mkDbParams name = do
  envPgDbHostParam <- mkParam "host=localhost" "host="     =<< lookupEnv "HASKBIKE_PGDBHOST"
  envPgDbPortParam <- mkParam "port=5432"      "port="     =<< lookupEnv "HASKBIKE_PGDBPORT"
  envUsername      <- mkParam ""               "user="     =<< lookupEnv "HASKBIKE_USERNAME"
  envPassword      <- mkParam ""               "password=" =<< lookupEnv "HASKBIKE_PASSWORD"

  pure (name, envPgDbHostParam, envPgDbPortParam, envUsername, envPassword)
  where
    -- takes a default value, a prefix, and an optional value
    mkParam :: String -> String -> Maybe String -> IO String
    mkParam defaultVal prefix = maybe (pure defaultVal) (pure . (prefix ++))


mkDatabaseConnectionPool :: MonadIO m => ConnectInfo -> m (Pool Connection)
mkDatabaseConnectionPool connInfo = do
  envTimeout <- liftIO $ lookupEnv "HASKBIKE_PG_CONNECT_TIMEOUT"
  let timeoutSecs = case (readMaybe :: String -> Maybe Int) =<< envTimeout of
        Just n | n > 0 -> n
        _              -> defaultConnectTimeoutSecs
  mkDatabaseConnectionPoolFrom (connectWithTimeout timeoutSecs) connInfo
{-# INLINE mkDatabaseConnectionPool #-}
mkDatabaseConnectionPoolFrom :: MonadIO m => (t -> IO Connection) -> t -> m (Pool Connection)
mkDatabaseConnectionPoolFrom connectFn param = liftIO $ do
  envSize <- lookupEnv "HASKBIKE_PG_POOL_SIZE"
  let poolSize = case (readMaybe :: String -> Maybe Int) =<< envSize of
        Just n | n > 0 -> n
        _              -> numCapabilities
  newPool $ defaultPoolConfig (connectFn param) close 300 poolSize
{-# INLINE mkDatabaseConnectionPoolFrom #-}
-- | Construct a 'ConnectInfo' using values from the HASKBIKE_{PGDBHOST,USERNAME,PASSWORD} environment variables.
mkDbConnectInfo :: MonadIO m => String -> m ConnectInfo
mkDbConnectInfo dbName = liftIO $ do
  envPgDbHostParam <- lookupEnv "HASKBIKE_PGDBHOST"
  envPgDbPortParam <- lookupEnv "HASKBIKE_PGDBPORT"
  envUsernameParam <- lookupEnv "HASKBIKE_USERNAME"
  envPasswordParam <- lookupEnv "HASKBIKE_PASSWORD"
  when (isNothing envPgDbHostParam) $ putStrLn "No HASKBIKE_PGDBHOST value found, using default"
  when (isNothing envPgDbPortParam) $ putStrLn "No HASKBIKE_PGDBPORT value found, using default"
  when (isNothing envUsernameParam) $ putStrLn "No HASKBIKE_USERNAME value found, using default"
  when (isNothing envPasswordParam) $ putStrLn "No HASKBIKE_PASSWORD value found, using default"
  pure $ ConnectInfo (fromMaybe (connectHost     defaultConnectInfo) envPgDbHostParam)
                     (fromMaybe (connectPort     defaultConnectInfo) ((readMaybe :: String -> Maybe Word16) =<< envPgDbPortParam))
                     (fromMaybe (connectUser     defaultConnectInfo) envUsernameParam)
                     (fromMaybe (connectPassword defaultConnectInfo) envPasswordParam)
                     dbName
