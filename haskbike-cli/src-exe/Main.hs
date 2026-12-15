module Main
     ( appMain
     , main
     ) where


import           Control.Monad                ( unless, when )

import           Data.Pool                    ( Pool )
import qualified Data.Text                    as T
import qualified Data.Text.IO                 as TIO
import           Data.Text.Lazy               ( toStrict )
import qualified Data.Text.Lazy               as TL
import           Data.Time                    ( TimeZone, getCurrentTimeZone )

import           Database.Beam.Postgres       ( ConnectInfo (connectPassword), Connection )

import           Effectful
import           Effectful.Concurrent         ( Concurrent, runConcurrent )
import           Effectful.Reader.Static      ( Reader, runReader )

import           Haskbike.API.BikeShare       ( bikeshareBaseUrl )
import           Haskbike.CLI.Database
import           Haskbike.CLI.Debug
import           Haskbike.CLI.Events
import           Haskbike.CLI.Options
import           Haskbike.CLI.Poll
import           Haskbike.CLI.Query
import           Haskbike.CLI.Replay
import           Haskbike.CLI.Server
import           Haskbike.Database.Connection ( mkDatabaseConnectionPool, mkDbConnectInfo )
import           Haskbike.Effects.Database    ( Database, runDatabase )
import           Haskbike.Effects.GbfsClient  ( GbfsClient, runGbfsClient )
import           Haskbike.Effects.Log         ( Log, LogAction, Message, Severity (..), logDebug, logError, logInfo,
                                                mkLogAction, runLogColog )
import           Haskbike.Version

import           Network.HTTP.Client          ( newManager )
import           Network.HTTP.Client.TLS      ( tlsManagerSettings )

import           Options.Applicative

import           Prelude                      hiding ( log, unwords )

import           System.Exit                  ( exitSuccess )
import           System.IO

import           Text.Pretty.Simple.Extras


main :: IO ()
main = do
  -- Parse command line options.
  options <- customExecParser (prefs $ helpShowGlobals <> showHelpOnEmpty <> showHelpOnError) opts

  -- Check if version flag was used.
  when (optVersion options) $ do
    printVersionFromCabalAndGit
    exitSuccess

  -- Log options when verbosity is high enough.
  when (length (optVerbose options) >= 3) $ runEff . runLogColog logStdoutAction $
    logDebug $ "Options: " <> toStrict (pShowCompact options)

  -- Get the current time zone.
  timeZone <- getCurrentTimeZone

  -- Set up database connection pool.
  connInfo <- mkDbConnectInfo (optDatabase options)
  runEff . runLogColog logStdoutAction $
    logInfo $ "Using database connection: " <> (TL.toStrict . pShowCompact . obfuscatePassword) connInfo
  connPool <- mkDatabaseConnectionPool connInfo

  -- Create HTTPS client manager.
  clientManager <- newManager tlsManagerSettings

  -- Configure logging action.
  let logAction = mkLogAction (logLevel options) (optLogRichOutput options)

  -- Disable stdout and stderr bufferring when --unbuffered is set.
  unless (optLogBuffering options) disableOutputBuffering

  -- Run the application.
  runEff
    . runConcurrent
    . runLogColog logAction
    . runReader timeZone
    . runDatabase (logDatabase options) connPool
    . runGbfsClient clientManager bikeshareBaseUrl
    $ appMain (logDatabase options) connPool logAction options
  where
    -- Obfuscate password by replacing with asterisks.
    obfuscatePassword connInfo = (connInfo { connectPassword = map (const '*') (connectPassword connInfo) })

    -- | Log database operations only when '--log-database' is given.
    logDatabase = optLogDatabase

    -- | Logging action for stdout.
    logStdoutAction :: LogAction IO Message
    logStdoutAction = mkLogAction Debug False

    printVersionFromCabalAndGit = do
      TIO.putStrLn $ "Version: " <> getCabalVersion
      TIO.putStrLn $ "Git revision: " <> getGitVersion

    opts :: ParserInfo Options
    opts = info (parseOptions <**> helper)
           ( fullDesc
          <> progDesc "Toronto Bikeshare CLI and API client."
          <> header "Toronto Bikeshare" )


-- | Main application entry point.
appMain :: (Database :> es, GbfsClient :> es, Log :> es, Reader TimeZone :> es, Concurrent :> es, IOE :> es)
        => Bool -> Pool Connection -> LogAction IO Message -> Options -> Eff es ()
appMain logDb connPool logAction options = do
  logInfo $ "Starting Toronto Bikeshare CLI with verbosity '" <> T.pack (show (logLevel options)) <> "'."
  logInfo $ "Version: " <> getCabalVersion <> " | " <> getGitVersion

  -- Dispatch to appropriate command.
  dispatchDatabase options
  case optCommand options of
    (Poll p)      -> dispatchPoll p
    (Query q)     -> dispatchQuery q
    QueryApi      -> logError "Not implemented."
    (Events e)    -> dispatchEvents (optEventsSubcommand e)
    (DebugMisc d) -> dispatchDebug d
    (Database _)  -> pure ()
    (Server sv)   -> dispatchServer logDb connPool logAction sv
    (Replay r)    -> dispatchReplay r

-- Convert CLI options to a logging severity.
logLevel :: Options -> Severity
logLevel options = case length (optVerbose options) of
  0 -> Warning
  1 -> Info
  2 -> Debug
  3 -> Debug
  _ -> Debug


disableOutputBuffering :: IO ()
disableOutputBuffering = do
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering
