{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Utility functions for polling the API.

module Haskbike.CLI.Poll.Utils
     ( ResponseValid (..)
     , logBraces
     , mkQueryFailure
     , processWrapper
     ) where

import           Data.Aeson
import           Data.Maybe                         ( fromMaybe )
import           Data.String                        ( IsString )
import qualified Data.Text                          as T
import           Data.Time
import           Data.Time.Extras

import           Effectful

import           Haskbike.API.ResponseWrapper
import           Haskbike.Database.EndpointQueried
import           Haskbike.Database.Tables.QueryLogs
import           Haskbike.Effects.Log               ( Log, logDebug )

import           Servant.Client


-- * Helper functions.

data ResponseValid a where
  StaleResponse :: Int -> ResponseValid a
  ValidResponse :: a -> ResponseValid a


-- | Determines if the response is stale.
processWrapper :: Log :> es
               => EndpointQueried -> ResponseWrapper a -> Int -> Eff es (ResponseValid (ResponseWrapper a))
processWrapper ep resp pLastUpdated = do
  logDebug (lastUpdatedLog ep pLastUpdated lastUpdated timeElapsed)
  if timeElapsed < 0
    then pure (StaleResponse (-timeElapsed))
    else pure (ValidResponse resp)
  -- Crappy API returned stale data.
  where
    lastUpdated = (utcToPosix . _respLastUpdated) resp
    -- Time elapsed since last poll; also amount to extend poll by when negative.
    timeElapsed = lastUpdated - pLastUpdated


-- | Generates log message describing if response is stale or not.
lastUpdatedLog :: (Show a1, Show a2) => a1 -> Int -> Int -> a2 -> T.Text
lastUpdatedLog ep pLastUpdated lastUpdated timeElapsed =
  T.pack $ epTxt <> lastUpdatedMessage <> logBraces pLastUpdatedTxt <> " -> " <> logBraces lastUpdatedTxt <> " | " <> timeElapsedTxt
  where
    epTxt = logBraces (show ep)
    lastUpdatedMessage = if lastUpdated - pLastUpdated < 0 then " last updated went backwards: " else " last updated: "
    pLastUpdatedTxt = (show . posixToUtc) pLastUpdated
    lastUpdatedTxt  = (show . posixToUtc) lastUpdated
    timeElapsedTxt  = show timeElapsed <> "s"

-- | Adds braces around a message.
logBraces :: (Semigroup a, IsString a) => a -> a
logBraces txt = "[" <> txt <> "]"


-- | Build the query log record for a failed API client request. @error_json@ is populated
-- only when a 'DecodeFailure' carried a body that decodes as JSON, so the replay path can
-- re-decode it; every other failure stores JSON @null@.
mkQueryFailure :: UTCTime -> EndpointQueried -> ClientError -> QueryResult
mkQueryFailure curTime ep err =
  QueryFailure curTime ep (T.pack (errToQueryLog err)) (maybeDecodeFailure err)

errToQueryLog :: ClientError -> String
errToQueryLog (FailureResponse          req resp)       = "Failure response: "          <> show req <> " " <> show resp
errToQueryLog (DecodeFailure            txt _resp)      = "Decode failure: "            <> show txt
errToQueryLog (UnsupportedContentType   mediaType resp) = "Unsupported content type: "  <> show mediaType <> " " <> show resp
errToQueryLog (InvalidContentTypeHeader resp)           = "Invalid content type header" <> show resp
errToQueryLog (ConnectionError          exep)           = "Connection error: "          <> show exep

-- | Try to decode the response body as JSON, defaulting to 'Null' on failure.
maybeDecodeFailure :: ClientError -> Value
maybeDecodeFailure (DecodeFailure _ resp) = fromMaybe Null ((decode . responseBody) resp)
maybeDecodeFailure _                      = Null
