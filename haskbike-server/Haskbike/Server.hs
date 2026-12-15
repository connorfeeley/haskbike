{-# LANGUAGE AllowAmbiguousTypes   #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DerivingStrategies    #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes            #-}

-- | This module contains the server API to visualize BikeShare data.

module Haskbike.Server
     ( serveVisualization
     ) where


import           Control.Conditional                       ( condM )
import           Control.Monad.Except                      ( ExceptT (..) )

import           Data.Aeson
import qualified Data.ByteString.Builder                   as Builder
import           Data.Data                                 ( Proxy (..) )
import           Data.Default                              ( def )
import           Data.Function                             ( (&) )
import           Data.Pool                                 ( Pool )
import           Data.String.Conversions                   ( cs )
import qualified Data.String.Conversions.Monomorphic       as SCM
import qualified Data.Text                                 as T
import           Data.Time                                 ( TimeZone )

import           Database.Beam.Postgres                    ( Connection )

import           Effectful
import           Effectful.Concurrent                      ( runConcurrent )
import           Effectful.Error.Static                    ( runErrorNoCallStack )
import           Effectful.Reader.Static                   ( runReader )

import           Haskbike.Effects.Database                 ( runDatabase )
import           Haskbike.Effects.Log                      ( LogAction, Message, logError, runLogColog )
import           Haskbike.Server.API.TopLevel
import           Haskbike.Server.Middleware.Timing         ( mkRequestTimingMiddleware )
import           Haskbike.Server.Page.ErrorPage
import           Haskbike.ServerConfig

import           Lucid

import qualified Network.HTTP.Types                        as H
import           Network.Wai
import           Network.Wai.Handler.Warp                  as Warp
import           Network.Wai.Middleware.Gzip               ( GzipFiles (..), GzipSettings (..), defaultGzipSettings,
                                                             gzip )
import           Network.Wai.Middleware.RequestLogger
import           Network.Wai.Middleware.RequestLogger.JSON

import qualified Servant                                   as S
import qualified Servant.API.ContentTypes                  as S
import qualified Servant.Server.Generic                    as S

import           UnliftIO                                  ( Exception, SomeException, catch )


serveVisualization :: ServerConfig
                   -> TimeZone
                   -> Bool
                   -> Pool Connection
                   -> LogAction IO Message
                   -> IO ()
serveVisualization cfg tz logDb pool logAction = do
  -- Run with gzip compression if enabled.
  gzipM <- condM
    [ (pure (serverGzipCompression cfg), pure (gzip gzipSettings))
    , (pure True,                        pure id)
    ]

  logger <- mkServerLogger
  (_reqIdKey, timingM) <- mkRequestTimingMiddleware

  -- Run Warp/Wai server using specific settings.
  -- Middleware order (outermost first): timing -> logger -> gzip -> app.
  -- 'timingM' is outermost so its measurement covers the full handler time.
  runSettings (serverSettings cfg) (timingM (logger (gzipM (serverApp cfg tz logDb pool logAction))))


-- | Log requests as JSON with response headers.
mkServerLogger :: IO Middleware
mkServerLogger = mkRequestLogger def { outputFormat = CustomOutputFormatWithDetailsAndHeaders formatAsJSONWithHeaders }


gzipSettings :: GzipSettings
gzipSettings =
  defaultGzipSettings
  { gzipFiles = GzipCompress
  , gzipSizeThreshold = 860
  }



serverSettings :: ServerConfig -> Settings
serverSettings cfg =
  defaultSettings
    & setPort (serverPort cfg)
    & setTimeout (serverTimeoutSeconds cfg)
    & setOnExceptionResponse (onExceptionResponse (serverContactEmail cfg))

onExceptionResponse :: Exception e => T.Text -> e -> Response
onExceptionResponse email ex = do
  responseBuilder H.internalServerError500
                  [(H.hContentType, "text/html; charset=utf-8")]
                  renderErrorPage
  where
    renderErrorPage = Builder.stringUtf8 . SCM.fromLazyByteString . renderBS . toHtml $ ErrorPage email ex

-- | Natural transformation between 'Eff ServerEffects' and Servant's 'Handler' monad.
serverNt :: ServerConfig
         -> TimeZone
         -> Bool
         -> Pool Connection
         -> LogAction IO Message
         -> Eff ServerEffects a
         -> S.Handler a
serverNt cfg tz logDb pool logAction action = S.Handler . ExceptT $
  runEff
    . runConcurrent
    . runLogColog logAction
    . runDatabase logDb pool
    . runReader tz
    . runReader cfg
    $ runErrorNoCallStack @S.ServerError action `catch` \(ex :: SomeException) -> do
        logError $ "Caught unexpected exception: " <> T.pack (show ex)
        pure (Left (servantErrFromEx (serverContactEmail cfg) ex))

servantErrFromEx :: Exception e => T.Text -> e -> S.ServerError
servantErrFromEx email _ex =
  S.err500 { S.errBody    = "Internal server error. Contact " <> cs email <> " if the issue persists."
           , S.errHeaders = [("Content-Type", "application/text")]
           }

customFormatters :: S.ErrorFormatters
customFormatters = S.defaultErrorFormatters
  { S.bodyParserErrorFormatter = customFormatter
  , S.notFoundErrorFormatter = notFoundFormatter
  }

notFoundFormatter :: S.NotFoundErrorFormatter
notFoundFormatter req =
  S.err404 { S.errBody = cs $ "Path not found: " <> rawPathInfo req }

customFormatter :: S.ErrorFormatter
customFormatter tr req err =
  let
    -- aeson Value which will be sent to the client
    value = object ["combinator" .= show tr, "error" .= err]
    -- Accept header of the request
    accH = S.getAcceptHeader req
  in
  -- handleAcceptH is Servant's function that checks whether the client can accept a
  -- certain message type.
  -- In this case we call it with "Proxy '[JSON]" argument, meaning that we want to return a JSON.
  case S.handleAcceptH (Proxy :: Proxy '[S.JSON]) accH value of
    -- If client can't handle JSON, we just return the body the old way
    Nothing -> S.err400 { S.errBody = cs err }
    -- Otherwise, we return the JSON formatted body and set the "Content-Type" header.
    Just (ctypeH, body) -> S.err400
      { S.errBody = body
      , S.errHeaders = [("Content-Type", cs ctypeH)]
      }

serverApp :: ServerConfig -> TimeZone -> Bool -> Pool Connection -> LogAction IO Message -> S.Application
serverApp cfg tz logDb pool logAction =
  S.genericServeTWithContext (serverNt cfg tz logDb pool logAction) server (customFormatters S.:. S.EmptyContext)
