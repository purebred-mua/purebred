-- This file is part of purebred
-- Copyright (C) 2017-2026 Róman Joost
--
-- purebred is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <http://www.gnu.org/licenses/>.

{-# OPTIONS_GHC -fno-warn-unused-do-bind #-}


{-# OPTIONS_GHC -fno-warn-unused-do-bind #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE OverloadedStrings #-}

module UAT.Search
  ( testCancelPendingSearch
  , testReplacePendingSearch
  , testSearchRelated
  ) where

import UAT.Common

import Data.Char (chr)
import System.IO.Temp (emptySystemTempFile)
import Data.Either (isRight)
import Data.Foldable (for_)
import Control.Concurrent (threadDelay)
import System.IO (hPutStr, stderr)
import System.Environment (lookupEnv)
import qualified System.Environment as Env
import System.FilePath.Posix ((</>))
import Control.Monad (filterM, void, when)
import Data.Maybe (fromMaybe, isJust)
import Data.List (isInfixOf, sort, sortBy)
import qualified Data.ByteString.Char8 as B
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (MonadIO, MonadReader, ask, asks)
import Control.Monad.State (MonadState)
import System.Exit (die)

import Control.Lens (_init, _last, at, preview, set, to, view)
import System.Directory
  ( copyFile, getCurrentDirectory, listDirectory, removeDirectoryRecursive
  , removeFile, doesPathExist, findExecutable
  )
import System.Posix.Files (getFileStatus, isRegularFile, setFileMode)
import System.Process.Typed
  (byteStringInput, proc, readProcess_, setStdin)
import Test.Tasty (defaultMain)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure)
import Test.Tasty.Tmux

import Data.MIME
  (MIMEMessage, createTextPlainMessage, message, mime, parse,
  headers, buildMessage)


setUpPendingSearchConfig :: FilePath -> IO ()
setUpPendingSearchConfig confdir = do
  -- Keep the submission queued until the subsequent action has run by
  -- executing both in a single Brick handler.
  writeFile (confdir </> "purebred.hs") $ unlines
    [ "{-# LANGUAGE DataKinds #-}"
    , "{-# LANGUAGE OverloadedStrings #-}"
    , "{-# LANGUAGE TypeApplications #-}"
    , "import Purebred"
    , "main :: IO ()"
    , "main = purebred [usePlugin . tweakConfig $"
    , "  over (confIndexView . ivSearchThreadsKeybindings)"
    , "    ([ Keybinding (EvKey KEnter [])"
    , "         (done"
    , "           *> switchView @'Threads @'ListOfThreads"
    , "           *> switchView @'Threads @'SearchThreadsEditor"
    , "           *> abort"
    , "           *> switchView @'Threads @'ListOfThreads)"
    , "     , Keybinding (EvKey (KFun 2) []) (done !*> searchRelated)"
    , "     ] <>)]"
    ]
  precompileConfig confdir


testCancelPendingSearch :: PurebredTestCase
testCancelPendingSearch =
  purebredTmuxSession "cancelling reopened query preserves pending submission" $
  \step -> do
    confdir <- view envConfigDir <$> ask
    liftIO $ setUpPendingSearchConfig confdir
    startApplication
    void $ waitForCondition
      (Substring "Item 1 of 5") defaultRetries defaultBackoff

    step "enter a query matching two threads"
    sendKeys ":" (Substring "Threads-Search Editor")
    sendKeys "C-u" Unconditional
    sendKeys "frase@host.example" (Substring "frase@host.example")

    step "submit, reopen, and cancel before handling the queued submission"
    sendKeys "Enter" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "thread results agree with the restored submitted query"
    void $ waitForCondition
      (Substring "Item 1 of 2") defaultRetries defaultBackoff


testReplacePendingSearch :: PurebredTestCase
testReplacePendingSearch =
  purebredTmuxSession "related search supersedes pending submission" $
  \step -> do
    confdir <- view envConfigDir <$> ask
    liftIO $ setUpPendingSearchConfig confdir
    startApplication

    step "enter a query matching no threads"
    sendKeys ":" (Substring "Threads-Search Editor")
    sendKeys "C-u" Unconditional
    sendKeys "tag:doesnotexist" (Substring "tag:doesnotexist")

    step "submit then search related before handling the queued submission"
    sendKeys "F2" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "the pending query does not overwrite the related search results"
    void $ waitForCondition
      (Substring "Item 1 of 2") defaultRetries defaultBackoff


testSearchRelated :: PurebredTestCase
testSearchRelated = purebredTmuxSession "searches related" $
  \step -> do
    startApplication

    waitForCondition
      (Substring "Item 1 of 5") defaultRetries defaultBackoff >>= put
    assertRegexS (buildAnsiRegex ["37"] ["43"] [] <> "Aug'17 frase@host.exa")

    step "search related"
    sendKeys "+" (Substring "Item 1 of 2") >>= put
    void $ waitForCondition
      (Regex ("Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <> "frase@host.example[[:space:]]+"))
      defaultRetries defaultBackoff

    step "cancel edits to the related search"
    sendKeys ":" (Substring "Threads-Search Editor")
    sendKeys "discarded" (Substring "frase@host.examplediscarded")
    sendKeys "Escape" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "search related again without appending to the previous query"
    sendKeys "+" (Substring "Item 1 of 2") >>= put
    void $ waitForCondition
      (Regex ("Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <> "frase@host.example[[:space:]]+"))
      defaultRetries defaultBackoff

-- https://github.com/purebred-mua/purebred/issues/336
