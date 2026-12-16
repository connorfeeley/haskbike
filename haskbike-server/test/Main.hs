-- | Test entrypoint for haskbike-server.

module Main
     ( main
     ) where

import           Test.Tasty

import qualified TestOptimizations

import qualified TestStationMap


main :: IO ()
main = defaultMain $
  testGroup "haskbike-server tests"
    [ TestStationMap.tests
    , TestOptimizations.tests
    ]
