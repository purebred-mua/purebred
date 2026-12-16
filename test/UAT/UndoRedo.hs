-- This file is part of purebred
-- Copyright (C) 2026 Róman Joost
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
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE OverloadedStrings #-}

module UAT.UndoRedo
  ( testUndoRedo
  ) where

import UAT.Common

import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.ByteString.Char8 as B
import Control.Lens (view)
import Control.Monad.IO.Class (liftIO)
import System.Process.Typed (proc, readProcessStdout_)
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.Tmux

testUndoRedo :: PurebredTestCase
testUndoRedo = purebredTmuxSession "undo and redo a tag operation" $
  \step -> do
    startApplication

    step "nothing to undo or redo on a fresh session"
    snapshot
    assertRegexS (undoRedoIndicator 0 0)

    -- use the configured 'a' (archive) short cut from the config to
    -- tag the thread with +archive
    step "archive the selected thread"
    sendKeys "a" (Substring "archive") >>= put
    assertRegexS (undoRedoIndicator 1 0)

    step "undo reverts the change and moves it onto the redo stack"
    sendKeys "C-u" (Not (Substring "archive")) >>= put
    assertSubstringS "undo: 1 message"

    step "a no-op does not add history or discard redo"
    sendKeys "`" (Substring "Labels:")
    sendLine "+inbox" (Regex (undoRedoIndicator 0 1))

    step "redo re-applies the change"
    sendKeys "C-r" (Substring "archive") >>= put
    assertSubstringS "redo: 1 message"

    step "clear status message for redo"
    sendKeys "k" (Regex (undoRedoIndicator 1 0))

    notmuchcfg <- view envNotmuchConfig
    let dumpTags = liftIO $ readProcessStdout_ $
          proc "notmuch" ["--config=" <> notmuchcfg, "dump", "--include=tags"]
    before <- dumpTags

    step "select threads with different tags, including a multi-message thread"
    sendKeys "*" (Substring "Item 2 of 5")
    sendKeys "*" (Substring "Item 3 of 5")
    sendKeys "*" (Substring "Item 4 of 5")

    step "bulk tagging records only messages whose tags change"
    sendKeys "`" (Substring "Labels:")
    sendLine "+archive" (Regex (undoRedoIndicator 2 0))
    sendKeys "C-u" (Substring "undo: 3 message")
    restoredBulk <- dumpTags
    liftIO (restoredBulk @?= before)

    step "reset tags on all selected threads"
    sendKeys "1" (Substring "Item 1 of 5")
    sendKeys "*" (Substring "Item 2 of 5")
    sendKeys "*" (Substring "Item 3 of 5")
    sendKeys "*" (Substring "Item 4 of 5")
    sendKeys "`" (Substring "Labels:")
    sendLine "=+resetTag" (Regex (undoRedoIndicator 2 0)) >>= put
    assertSubstringS "resetTag"
    after <- dumpTags

    step "undo restores each message's own before snapshot"
    sendKeys "C-u" (Substring "undo: 4 message")
    restored <- dumpTags
    liftIO (restored @?= before)

    step "redo restores the after snapshots"
    sendKeys "C-r" (Substring "redo: 4 message")
    reapplied <- dumpTags
    liftIO (reapplied @?= after)

    step "snapshots can be restored repeatedly"
    sendKeys "C-u" (Substring "undo: 4 message")
    restoredAgain <- dumpTags
    liftIO (restoredAgain @?= before)

    step "tag a message in the mail view"
    sendKeys "1" (Substring "Item 1 of 5")
    sendKeys "Enter" (Substring "This is a test mail for purebred")
    beforeMail <- dumpTags
    sendKeys "`" (Substring "Labels:")
    sendLine "+compactSnapshot" (Regex (undoRedoIndicator 2 0)) >>= put
    assertSubstringS "compactSnapshot"
    assertConditionS (Not (Substring "Labels:"))
    afterMail <- dumpTags

    step "undo restores mail-view tags without replacing displayed mail"
    sendKeys "C-u" (Substring "undo: 1 message") >>= put
    assertSubstringS "This is a test mail for purebred"
    assertConditionS (Not (Substring "compactSnapshot"))
    restoredMail <- dumpTags
    liftIO (restoredMail @?= beforeMail)

    step "redo restores mail-view tags from the compact snapshot"
    sendKeys "C-r" (Substring "redo: 1 message") >>= put
    assertSubstringS "compactSnapshot"
    reappliedMail <- dumpTags
    liftIO (reappliedMail @?= afterMail)

undoRedoIndicator :: Int -> Int -> B.ByteString
undoRedoIndicator nundo nredo = T.encodeUtf8 . T.pack $
  "\x21b6 " <> show nundo <> " " <> show nredo <> " \x21b7"
