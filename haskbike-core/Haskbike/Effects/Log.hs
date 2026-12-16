{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE TypeFamilies #-}

module Haskbike.Effects.Log
     ( Log (..)
     , LogAction (..)
     , Message
     , Msg (..)
     , Severity (..)
     , logDebug
     , logError
     , logException
     , logInfo
     , logMsg
     , logWarning
     , mkLogAction
     , runLogColog
     , runLogList
     , runLogSilent
     ) where

import           Colog                        ( LogAction (..), Message, Msg (..), Severity (..), filterBySeverity,
                                                richMessageAction, simpleMessageAction )

import           Control.Exception            ( Exception, displayException )

import           Data.Text                    ( Text )
import qualified Data.Text                    as T

import           Effectful
import           Effectful.Dispatch.Dynamic   ( interpret, reinterpret, send )
import           Effectful.State.Static.Local ( modify, runState )

import           GHC.Stack                    ( HasCallStack, callStack, withFrozenCallStack )


data Log :: Effect where
  LogMessage :: Message -> Log m ()

type instance DispatchOf Log = 'Dynamic

logMsg :: (Log :> es, HasCallStack) => Severity -> Text -> Eff es ()
logMsg sev txt = send $ LogMessage (Msg sev callStack txt)

logDebug :: (Log :> es, HasCallStack) => Text -> Eff es ()
logDebug = withFrozenCallStack (logMsg Debug)

logInfo :: (Log :> es, HasCallStack) => Text -> Eff es ()
logInfo = withFrozenCallStack (logMsg Info)

logWarning :: (Log :> es, HasCallStack) => Text -> Eff es ()
logWarning = withFrozenCallStack (logMsg Warning)

logError :: (Log :> es, HasCallStack) => Text -> Eff es ()
logError = withFrozenCallStack (logMsg Error)

logException :: (Log :> es, Exception e, HasCallStack) => e -> Eff es ()
logException = withFrozenCallStack (logError . T.pack . displayException)

mkLogAction :: Severity -> Bool -> LogAction IO Message
mkLogAction severity enableRich =
  filterBySeverity severity msgSeverity $
    if enableRich then richMessageAction else simpleMessageAction

runLogColog :: IOE :> es => LogAction IO Message -> Eff (Log : es) a -> Eff es a
runLogColog action = interpret $ \_ -> \case
  LogMessage msg -> liftIO (unLogAction action msg)

runLogSilent :: Eff (Log : es) a -> Eff es a
runLogSilent = interpret $ \_ -> \case
  LogMessage _ -> pure ()

runLogList :: Eff (Log : es) a -> Eff es (a, [Message])
runLogList action = do
  (res, revMsgs) <- reinterpret (runState ([] :: [Message])) (\_ -> \case
    LogMessage msg -> modify (msg :)) action
  pure (res, reverse revMsgs)
