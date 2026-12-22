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

module UAT.Navigation
  ( testCanJumpToFirstListItem
  , testUserCanManipulateNMQuery
  , testUserCanMoveBetweenThreads
  , testUserCanSwitchBackToIndex
  , testStatusbarContext
  , testThreadSortStatus
  , testCycleThreadSort
  , testReadingProgress
  , testAboutDialog
  , testAboutDialogSmallTerminal
  ) where

import UAT.Common

import Control.Lens (view)
import Control.Monad (replicateM_)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text.Encoding as T
import qualified Data.ByteString.Char8 as B
import System.FilePath.Posix ((</>))
import System.Process.Typed (proc, runProcess_)
import Data.String (fromString)
import Data.Text.Encoding (encodeUtf8)
import Data.Version (showVersion)
import Purebred.Version (version)
import Purebred.UI.About (authors, aboutContributors)
import Test.Tasty.Tmux

testAboutDialog :: PurebredTestCase
testAboutDialog = purebredTmuxSession "About dialog preserves the current view" $
  \step -> do
    startApplication
    step "open About from the thread list"
    sendKeys "F1" (Substring "About Purebred") >>= put
    let title = "Purebred " <> showVersion version
        titlePadding = 1 + (60 - length title) `div` 2
    assertConditionS (Substring (fromString title))
    assertConditionS (Regex
      (fromString (replicate titlePadding ' ') <> buildAnsiRegex ["1"] [] []
        <> fromString title))
    assertConditionS (Substring
      "       A terminal mail user agent built around notmuch.       ")
    mapM_ (assertConditionS . Substring . encodeUtf8) authors
    assertConditionS (Substring "Contributors to this release:")
    mapM_ (assertConditionS . Substring . encodeUtf8) aboutContributors
    assertConditionS (Not (Substring "Up/Down:"))
    assertConditionS (Not (Substring "Enter, Esc or q: close."))

    step "other keys must not reach the thread list"
    sendKeys "m" (Substring "About Purebred")
    sendKeys "Escape" (Not (Substring "About Purebred")) >>= put
    assertConditionS (Substring "Testmail with whitespace")
    assertConditionS (Not (Substring "Subject:"))

    step "open About from mail view"
    sendKeys "Enter" (Substring "This is a test mail for purebred")
    step "show the modal over mail"
    sendKeys "F1" (Substring "About Purebred")
    step "q restores mail"
    sendKeys "q" (Not (Substring "About Purebred")) >>= put
    assertConditionS (Substring "This is a test mail for purebred")

    step "Enter closes without reaching the underlying view"
    sendKeys "F1" (Substring "About Purebred")
    sendKeys "Enter" (Not (Substring "About Purebred")) >>= put
    assertConditionS (Substring "This is a test mail for purebred")

    step "open About from help"
    sendKeys "?" (Substring "Mail Viewer")
    sendKeys "F1" (Substring (fromString title))
    sendKeys "Escape" (Not (Substring (fromString title))) >>= put
    assertConditionS (Substring "Mail Viewer")

testAboutDialogSmallTerminal :: PurebredTestCase
testAboutDialogSmallTerminal =
  purebredTmuxSession "About credits remain accessible on small terminals" $ \step -> do
    startApplication
    session <- view envSessionName
    let contributors = if null aboutContributors
          then ["No additional contributors in this release range."]
          else aboutContributors
        bodyRows = 6 + length authors + length contributors
        -- Leave at least one body row outside the viewport.
        terminalHeight = min 16 (bodyRows + 4)
        pages = (bodyRows + terminalHeight - 6) `div` (terminalHeight - 5)
        title = Substring (fromString ("Purebred " <> showVersion version))
        lastName = Substring (encodeUtf8 (last contributors))
    liftIO $ runProcess_ $ proc "tmux"
      ["resize-window", "-t", session, "-x", "80", "-y", show terminalHeight]

    step "the dialog fits without clipping the Close button"
    sendKeys "F1" (Substring "About Purebred") >>= put
    assertConditionS (Substring "Close")
    assertConditionS title

    assertConditionS (Not lastName)
    step "End reaches the final contributor without hiding Close"
    sendKeys "End" lastName >>= put
    assertConditionS (Substring "Close")
    step "arrow keys scroll in both directions"
    sendKeys "Up" (Not lastName)
    sendKeys "Down" lastName
    step "Home and page keys navigate the full body"
    sendKeys "Home" title
    replicateM_ (pages - 1) (sendKeys "NPage" (Substring "Close"))
    sendKeys "NPage" lastName
    replicateM_ (pages - 1) (sendKeys "PPage" (Substring "Close"))
    sendKeys "PPage" title
    sendKeys "End" lastName
    step "reopening the dialog resets its scroll position"
    sendKeys "Escape" (Not (Substring "About Purebred"))
    sendKeys "F1" title
    sendKeys "Enter" (Not (Substring "About Purebred"))
    pure ()


testReadingProgress :: PurebredTestCase
testReadingProgress = purebredTmuxSession "message reading progress" $
  \step -> do
    startApplication
    session <- view envSessionName
    let resize width height = liftIO $ runProcess_ $ proc "tmux"
          ["resize-window", "-t", session, "-x", show (width :: Int), "-y", show (height :: Int)]
        top = Regex "Message 1 of 2[[:space:]]+\\[-{20}\\] Top"
        percentage = Regex "Message 1 of 2[[:space:]]+\\[#{1,19}-{1,19}\\] ([1-9]|[1-9][0-9])%"
        secondTop = Regex "Message 2 of 2[[:space:]]+\\[-{20}\\] Top"
    resize 80 20

    step "opening a long message starts at the top"
    sendKeys "Down" (Substring "Thread 2 of 5")
    sendKeys "Down" (Substring "Thread 3 of 5")
    sendKeys "Enter" top

    step "page scrolling updates progress immediately in both directions"
    sendKeys "Space" percentage
    sendKeys "BSpace" top

    step "body search retains reading progress"
    sendKeys "/" (Regex "Find in message \\| Message 1 of 2[[:space:]]+\\[-{20}\\] Top")
    sendKeys "Escape" top

    step "the bar shrinks and then falls back to text on narrow terminals"
    resize 50 20
    waitForCondition
      (Regex "Message 1 of 2[[:space:]]+\\[-{8,19}\\] Top") defaultRetries defaultBackoff
    resize 40 20
    waitForCondition (Substring "Message 1 of 2 | Top") defaultRetries defaultBackoff
    snapshot
    assertConditionS (Not (Regex "\\[[#-]{8,20}\\]"))
    assertSubstringS (T.encodeUtf8 "\x21b6 0 0 \x21b7")
    resize 80 20
    waitForCondition top defaultRetries defaultBackoff

    step "scrolling to the end shows Bottom"
    replicateM_ 30 (sendKeys "Space" Unconditional)
    waitForCondition
      (Regex "Message 1 of 2[[:space:]]+\\[#{20}\\] Bottom") defaultRetries defaultBackoff

    step "resizing recalculates progress without another keypress"
    resize 80 200
    waitForCondition top defaultRetries defaultBackoff
    resize 80 20
    waitForCondition top defaultRetries defaultBackoff

    step "changing messages resets progress"
    sendKeys "Space" percentage
    sendKeys "j" secondTop

    step "attachment focus hides reading progress"
    sendKeys "v" (Substring "Attachment 1 of")
    snapshot
    assertConditionS (Not (Regex "\\[[#-]{8,20}\\]"))
    sendKeys "q" secondTop

    step "returning to the thread list hides reading progress"
    sendKeys "Escape" (Substring "Thread 3 of 5")
    snapshot
    assertConditionS (Not (Regex "\\[[#-]{8,20}\\]"))


testStatusbarContext :: PurebredTestCase
testStatusbarContext = purebredTmuxSession "status bar preserves editor context" $
  \step -> do
    startApplication
    snapshot
    assertSubstringS "Thread 1 of 5 | Sort: newest"

    step "search keeps the thread position"
    sendKeys ":" (Substring "Search mail | Thread 1 of 5 | Sort: newest")
    sendKeys "Escape" (Substring "Thread 1 of 5 | Sort: newest")

    step "tagging names the current thread as its target"
    sendKeys "`" (Substring "Tag current thread")
    sendKeys "Escape" (Substring "Thread 1 of 5")

    step "message context does not repeat the visible subject"
    sendKeys "Enter" (Substring "Message 1 of 1")
    snapshot
    assertRegexS "Message 1 of 1[[:space:]]+\\[-{20}\\] Top"
    assertConditionS (Not (Substring "Sort:"))
    sendKeys "`" (Substring "Tag current message")
    sendKeys "Escape" (Substring "Message 1 of 1")

    step "body search keeps the message position"
    sendKeys "/" (Substring "Find in message | Message 1 of 1")
    sendKeys "Escape" (Substring "Message 1 of 1")

    step "narrow terminals retain counters on the same row"
    waitForCondition (Regex "New: [1-9]") defaultRetries defaultBackoff
    session <- view envSessionName
    liftIO $ runProcess_ $ proc "tmux"
      ["resize-window", "-t", session, "-x", "40", "-y", "24"]
    waitForCondition
      (Regex "Message 1 of 1[^\n]*New: [1-9]") defaultRetries defaultBackoff

    step "composition hides unrelated mail counters"
    sendKeys "Escape" (Substring "Thread ")
    sendKeys "m" (Substring "Compose: From")
    snapshot
    assertConditionS (Not (Substring "New:"))
    assertConditionS (Not (Substring "Sort:"))
    assertSubstringS (T.encodeUtf8 "\x21b6 0 0 \x21b7")


testThreadSortStatus :: String -> String -> PurebredTestCase
testThreadSortStatus order label =
  purebredTmuxSession ("status bar shows " <> label <> " thread sorting") $
    \step -> do
      confdir <- view envConfigDir
      liftIO $ do
        writeFile (confdir </> "purebred.hs") $ unlines
          [ "import Purebred"
          , "main :: IO ()"
          , "main = purebred [usePlugin . tweakConfig $"
          , "  set (confNotmuch . nmThreadSort) " <> order <> "]"
          ]
        precompileConfig confdir
      startApplication
      let context = B.pack ("Thread 1 of 5 | Sort: " <> label)
      waitForCondition (Substring context) defaultRetries defaultBackoff

      step "search preserves the configured thread sort indicator"
      sendKeys ":" (Substring ("Search mail | " <> context))
      sendKeys "C-u" Unconditional
      sendLine "id:missing@example.invalid"
        (Substring (B.pack ("No threads | Sort: " <> label)))


testCycleThreadSort :: PurebredTestCase
testCycleThreadSort = purebredTmuxSession "cycle thread sorting from the thread list" $
  \step -> do
    startApplication

    step "o remains text input in the search editor"
    sendKeys ":" (Substring "Search mail | Thread 1 of 5 | Sort: newest")
    sendKeys "o" (Regex "Query:.*tag:inboxo")
    sendKeys "Escape" (Substring "Thread 1 of 5 | Sort: newest")

    step "cycling refreshes results and clears marks"
    sendKeys "*" (Substring "Thread 2 of 5 | 1 marked")
    sendKeys "o" (Regex (selectedListItem <> "Jan'70.*Example multipart/mixed"))
    snapshot
    assertSubstringS "Thread 1 of 5 | Sort: oldest"
    assertConditionS (Not (Substring " marked"))

    step "cycling reaches message ID and unsorted orders"
    sendKeys "o" (Regex (selectedListItem <> "Feb'17.*WIP Refactor"))
    snapshot
    assertSubstringS "Thread 1 of 5 | Sort: message ID"
    sendKeys "o" (Substring "Thread 1 of 5 | Sort: unsorted")

    step "cycling wraps back to newest-first"
    sendKeys "o" (Regex (selectedListItem <> "Aug'17.*Testmail with whitespace"))
    snapshot
    assertSubstringS "Thread 1 of 5 | Sort: newest"

    step "cycling preserves the current search"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendLine "subject:Purebred" (Substring "Thread 1 of 1 | Sort: newest")
    sendKeys "o" (Substring "Thread 1 of 1 | Sort: oldest")
    sendKeys ":" (Regex "Query:.*subject:Purebred")


testUserCanMoveBetweenThreads :: PurebredTestCase
testUserCanMoveBetweenThreads = purebredTmuxSession "user can navigate between threads" $
  \step -> do
    startApplication
    -- assert that the first mail is really the one we're later navigating back
    -- to
    snapshot
    assertRegexS (buildAnsiRegex [] ["37"] ["43"] <> "Aug'17.*Testmail with whitespace")

    step "View Mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "Navigate down the threads list"
    sendKeys "J" (Substring "HOLY PUREBRED")

    step "Navigate up the threads list"
    sendKeys "K" (Substring "This is a test mail for purebred")


testCanJumpToFirstListItem :: PurebredTestCase
testCanJumpToFirstListItem = purebredTmuxSession "can jump to first and last mail" $
  \step -> do
    startApplication

    step "Jump to last mail"
    sendKeys "G" (Substring "5 of 5")

    step "Jump to first mail"
    sendKeys "1" (Substring "1 of 5")


testUserCanManipulateNMQuery :: PurebredTestCase
testUserCanManipulateNMQuery =
   purebredTmuxSession
        "manipulating notmuch search query results in empty index" $
        \step -> do
          startApplication
          step "focus command"
          sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

          step "delete all input"
          sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] []))

          step "search for non existing tags yielding no results"
          sendLine "does not match anything" (Substring "No threads")

          step "search for mail correctly tagged"
          sendKeys ":" (Regex ("Query: " <> buildAnsiRegex [] ["37"] [] <> "does"))
          sendKeys "C-u" (Regex (buildAnsiRegex [] ["39"] []))

          step "enter new tag"
          sendLine "tag:replied" (Substring "1 of 1")

          step "open thread"
          sendKeys "Enter" (Substring "This is Purebred")

          step "view currently selected mail"
          sendKeys "Enter" (Substring "HOLY PUREBRED")


testUserCanSwitchBackToIndex :: PurebredTestCase
testUserCanSwitchBackToIndex =
  purebredTmuxSession "user can switch back to mail index during composition" $
        \step -> do
            startApplication
            step "start composition"
            sendKeys "m" (Substring "From")

            step "enter from email"
            sendKeys "C-a" Unconditional
            sendKeys "C-k" Unconditional
            sendKeys "testuser@foo.test\r" (Substring "To")

            step "enter to: email"
            sendKeys "user@to.test\r" (Substring "Subject")

            step "enter subject"
            sendKeys "test subject\r" (Substring "~")

            step "enter mail body"
            sendKeys "iThis is a test body" (Substring "body")

            step "exit insert mode in vim"
            sendKeys "Escape" (Substring "body")

            step "exit vim"
            sendKeys ": x\r" (Regex "From: testuser@foo.test")

            step "switch back to index"
            sendKeys "Tab" (Substring "Testmail")

            step "switch back to the compose editor"
            sendKeys "Tab" (Substring "test subject")
