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
  , testHaskelinePaste
  , testThreadListPaste
  ) where

import UAT.Common

import System.FilePath.Posix ((</>))
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)

import Control.Lens (view)
import Test.Tasty.Tmux


testThreadListPaste :: PurebredTestCase
testThreadListPaste =
  purebredTmuxSession "bracketed paste in the thread list does not execute commands" $
  \step -> do
    startApplication

    step "paste the compose binding while the thread list is focused"
    pasteText "m"

    step "a separately typed key still opens search rather than composition"
    sendKeys ":" (Substring "Search mail") >>= put
    assertSubstringS "1 of 5"
    assertConditionS (Not (Substring "Compose:"))


testHaskelinePaste :: PurebredTestCase
testHaskelinePaste =
  purebredTmuxSession "bracketed paste in Haskeline stays in the query editor" $
  \step -> do
    startApplication
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendKeys "frase@" (Substring "frase@")

    step "paste line breaks and controls without submitting or cancelling"
    pasteText "host.example\r\n\t\n\ESC\BEL\ETX\NAK\DEL"
    sendKeys "x" (Substring "frase@host.example    x") >>= put
    assertSubstringS "Search mail"
    assertSubstringS "1 of 5"

    step "submit the sanitized query with a separately typed Enter"
    sendKeys "BSpace" (Substring "frase@host.example")
    sendKeys "Enter" (Substring "1 of 2") >>= put
    assertConditionS (Not (Substring "Search mail"))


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
      (Substring "1 of 5") defaultRetries defaultBackoff

    step "enter a query matching two threads"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendKeys "frase@host.example" (Substring "frase@host.example")

    step "submit, reopen, and cancel before handling the queued submission"
    sendKeys "Enter" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "thread results agree with the restored submitted query"
    void $ waitForCondition
      (Substring "1 of 2") defaultRetries defaultBackoff


testReplacePendingSearch :: PurebredTestCase
testReplacePendingSearch =
  purebredTmuxSession "related search supersedes pending submission" $
  \step -> do
    confdir <- view envConfigDir <$> ask
    liftIO $ setUpPendingSearchConfig confdir
    startApplication

    step "enter a query matching no threads"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendKeys "tag:doesnotexist" (Substring "tag:doesnotexist")

    step "submit then search related before handling the queued submission"
    sendKeys "F2" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "the pending query does not overwrite the related search results"
    void $ waitForCondition
      (Substring "1 of 2") defaultRetries defaultBackoff


testSearchRelated :: PurebredTestCase
testSearchRelated = purebredTmuxSession "searches related" $
  \step -> do
    startApplication

    waitForCondition
      (Substring "1 of 5") defaultRetries defaultBackoff >>= put
    assertRegexS (buildAnsiRegex ["37"] ["43"] [] <> "Aug'17 frase@host.exa")

    step "search related"
    sendKeys "+" (Substring "1 of 2") >>= put
    void $ waitForCondition
      (Regex ("Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <> "frase@host.example[[:space:]]+"))
      defaultRetries defaultBackoff

    step "cancel edits to the related search"
    sendKeys ":" (Substring "Search mail")
    sendKeys "discarded" (Substring "frase@host.examplediscarded")
    sendKeys "Escape" (Regex $
      "Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <>
      "frase@host.example[[:space:]]+")

    step "search related again without appending to the previous query"
    sendKeys "+" (Substring "1 of 2") >>= put
    void $ waitForCondition
      (Regex ("Query:[[:space:]]" <> buildAnsiRegex ["34"] [] [] <> "frase@host.example[[:space:]]+"))
      defaultRetries defaultBackoff

-- https://github.com/purebred-mua/purebred/issues/336
