{-# LANGUAGE TemplateHaskell #-}

-- | This module provides the version information for the package.

module Haskbike.Version
     ( formatGitVersion
     , getCabalVersion
     , getGitHash
     , getGitVersion
     , version
     ) where

import qualified Data.Text           as T
import           Data.Version        ( showVersion )

import           GitHash

import           Paths_haskbike_core ( version )

gi :: GitInfo
gi = $$tGitInfoCwd

getCabalVersion :: T.Text
getCabalVersion = (T.pack . showVersion) version

getGitVersion :: T.Text
getGitVersion = formatGitVersion tag date dirty
  where
    tag   = T.pack $ giTag        gi
    date  = T.pack $ giCommitDate gi
    dirty = giDirty      gi

formatGitVersion :: T.Text -> T.Text -> Bool -> T.Text
formatGitVersion tag date dirty = tag <> " " <> if dirty then "(dirty)" else "" <> " " <> date

getGitHash :: T.Text
getGitHash = (T.pack . giHash) gi
