-- | Test entrypoint for haskbike-server.

module Main
     ( main
     ) where

import           Test.Tasty

import qualified TestExternalAssets

import qualified TestOptimizations

import qualified TestStationMap


main :: IO ()
main = defaultMain $
  testGroup "haskbike-server tests"
    [ TestExternalAssets.tests
    , TestStationMap.tests
    , TestOptimizations.tests
    ]
