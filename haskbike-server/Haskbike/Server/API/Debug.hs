{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DerivingStrategies    #-}
{-# LANGUAGE PartialTypeSignatures #-}

-- |

module Haskbike.Server.API.Debug
     ( debugApiHandler
     , parentDebugApiHandler
     ) where

import           Data.Aeson                             ( ToJSON (..), Value )
import           Data.Maybe                             ( isJust )
import qualified Data.Text                              as T
import           Data.Time                              ( TimeZone )

import           Effectful
import           Effectful.Reader.Static                ( Reader )

import           Haskbike.Database.DaysAgo
import           Haskbike.Database.Operations.Debug
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Database              ( Database )
import           Haskbike.Effects.Log                   ( Log, logInfo )
import           Haskbike.Server.API.Debug.QueryLogs
import           Haskbike.Server.Page.Debug.LandingPage
import           Haskbike.Server.Routes.Debug
import           Haskbike.Version

import           Servant.Server.Generic                 ( AsServerT )


-- * Handlers

parentDebugApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es) => ParentDebugAPI (AsServerT (Eff es))
parentDebugApiHandler =
  ParentDebugAPI { debugPage     = debugPageHandler
                 , debugApi      = debugApiHandler
                 }


debugApiHandler :: (Database :> es, Log :> es, Reader TimeZone :> es, IOE :> es) => DebugAPI (AsServerT (Eff es))
debugApiHandler =
  DebugAPI { serverVersion = versionHandler
           , queryApi      = queryApiHandler
           , errorsApi     = errorsApiHandler
           , sleepDatabase = sleepDatabaseHandler
           }

versionHandler :: Eff es ServerVersion
versionHandler = pure ServerVersion { _serverVersion    = getCabalVersion
                                    , _serverGitVersion = getGitVersion
                                    , _serverGitHash    = getGitHash
                                    }


sleepDatabaseHandler :: Log :> es => Int -> Eff es ()
sleepDatabaseHandler seconds = do
  logInfo $ "Asked to sleep database for " <> (T.pack . show) seconds <> " seconds. Not sleeping."
  -- throwString "This will print last as an error message"
  --   `finally` logInfo "This will print second"
  -- pool <- getDBConnectionPool
  -- _ :: [Only ()] <- liftIO $ withResource pool (\conn -> query_ conn (fromString ("SELECT pg_sleep(" ++ show seconds ++ ")")))
  pure ()


-- * ErrorAPI handlers

errorsApiHandler :: (Database :> es, Log :> es) => ErrorsAPI (AsServerT (Eff es))
errorsApiHandler = ErrorsAPI
  { latestErrors = latestErrorsHandler
  , errorsSince  = errorsSinceHandler
  }


errorsSinceHandler :: (Database :> es, Log :> es) => DaysAgo -> Eff es Value
errorsSinceHandler days@(DaysAgo daysAgo) = do
  logInfo $ "Querying errors since " <> (T.pack . show) daysAgo
  errors <- latestQueryErrors days

  let x = filter (isJust . _queryLogErrJson) errors
  let e = _queryLogErrMsg <$> x
  pure $ toJSON e


latestErrorsHandler :: (Database :> es, Log :> es) => Integer -> Eff es Value
latestErrorsHandler limit = do
  logInfo "Querying latest errors"
  errors <- queryErrors limit

  let x = filter (isJust . _queryLogErrMsg) errors
  let e = _queryLogErrMsg <$> x
  pure $ toJSON e

debugPageHandler :: Log :> es => Eff es DebugLandingPage
debugPageHandler = do
  logInfo "Rendering debug page"
  pure DebugLandingPage
