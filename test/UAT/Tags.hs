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

module UAT.Tags
  ( testAbortedEditsResetState
  , testBulkActionsOnMailsByInput
  , testBulkActionsOnThreadsByInput
  , testBulkActionsOnThreadsByKeybinding
  , testManageTagsOnMails
  , testManageTagsOnThreads
  , testMarkedScope
  , testRejectsInvalidTaggingInputOnEnter
  , testSetsMailToRead
  , testShowsInvalidTaggingInput
  , testUpdatesReadState
  ) where

import UAT.Common

import qualified Data.Text.Encoding as T
import Test.Tasty.Tmux


testMarkedScope :: PurebredTestCase
testMarkedScope = purebredTmuxSession "marked counts and tagging scope" $
  \step -> do
    startApplication

    step "mark threads independently of the highlighted item"
    sendKeys "*" (Substring "Thread 2 of 5 | 1 marked")
    sendKeys "*" (Substring "Thread 3 of 5 | 2 marked")
    sendKeys "`" (Substring "Tag 2 marked threads")
    sendKeys "Escape" (Substring "Thread 3 of 5 | 2 marked")

    step "unmarking decrements the count"
    sendKeys "Up" (Substring "Thread 2 of 5 | 2 marked")
    sendKeys "*" (Substring "Thread 3 of 5 | 1 marked")
    sendKeys "`" (Substring "Tag 1 marked thread")
    sendKeys "Escape" (Substring "Thread 3 of 5 | 1 marked")
    sendKeys "1" (Substring "Thread 1 of 5 | 1 marked")
    sendKeys "*" (Substring "Thread 2 of 5")
    sendKeys "`" (Substring "Tag current thread")
    sendKeys "Escape" (Substring "Thread 2 of 5")

    step "replacing search results clears thread marks"
    sendKeys "*" (Substring "Thread 3 of 5 | 1 marked")
    sendKeys ":" (Substring "Search mail")
    sendKeys "Enter" (Substring "Thread 1 of 5")
    snapshot
    assertConditionS (Not (Substring " marked"))

    step "thread marks do not count as marked messages"
    sendKeys "Down" (Substring "Thread 2 of 5")
    sendKeys "Down" (Substring "Thread 3 of 5")
    sendKeys "*" (Substring "Thread 4 of 5 | 1 marked")
    sendKeys "Up" (Substring "Thread 3 of 5 | 1 marked")
    sendKeys "Enter" (Substring "Message 1 of 2")
    sendKeys "`" (Substring "Tag current message")
    sendKeys "Escape" (Substring "Message 1 of 2")

    step "message tagging uses marks rather than the highlighted item"
    sendKeys "*" (Substring "Message 2 of 2 | 1 marked")
    sendKeys "`" (Substring "Tag 1 marked message")
    sendKeys "Escape" (Substring "Message 2 of 2 | 1 marked")
    sendKeys "*" (Substring "Message 2 of 2 | 2 marked")
    sendKeys "`" (Substring "Tag 2 marked messages")

    step "completing a bulk tag operation clears its marks"
    sendLine "+inbox" (Substring "Message 2 of 2")
    snapshot
    assertConditionS (Not (Substring " marked"))

    step "changing threads clears message marks but retains thread marks"
    sendKeys "*" (Substring "Message 2 of 2 | 1 marked")
    sendKeys "J" (Substring "Message 1 of 1")
    snapshot
    assertConditionS (Not (Substring " marked"))
    sendKeys "q" (Substring "Thread 4 of 5 | 1 marked")

    step "an empty list has no marking or tagging target"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendLine "tag:doesnotexist" (Substring "No threads")
    sendKeys "*" (Substring "No threads")
    sendKeys "`" (Substring "No threads to tag")


testAbortedEditsResetState :: PurebredTestCase
testAbortedEditsResetState = purebredTmuxSession "aborted edits reset editor back to initial state" $
  \step -> do
    startApplication

    step "edit search query"
    assertEditorResetsToInitialValue
      step
      ":"
      ("Query: " <> buildAnsiRegex [] ["37"] [] <> "tag:inbox")
      ("Query: " <> buildAnsiRegex [] ["34"] [] <> "tag:inbox")

    composeNewMail step

    step "edit Subject: field"
    assertEditorResetsToInitialValue
      step
      "s"
      ("Subject: " <> buildAnsiRegex [] ["37"] [] <> "Draft mail subject")
      "Subject: Draft mail subject"

    step "edit BCC: field"
    assertEditorResetsToInitialValue
      step
      "b"
      ("Bcc: " <> buildAnsiRegex [] ["37"] [])
      "Bcc:"

    step "edit CC: field"
    assertEditorResetsToInitialValue
      step
      "c"
      ("Cc: " <> buildAnsiRegex [] ["37"] [])
      "Cc:"

    step "edit From: field"
    assertEditorResetsToInitialValue
      step
      "f"
      ("From: " <> buildAnsiRegex [] ["37"] [] <> "\"Joe Bloggs\" <joe@foo.test>")
      "From: \"Joe Bloggs\" <joe@foo.test>"

    step "edit To: field"
    assertEditorResetsToInitialValue
      step
      "t"
      ("To: " <> buildAnsiRegex [] ["37"] [] <> "user@to.test")
      "To: user@to.test"



testBulkActionsOnMailsByInput :: PurebredTestCase
testBulkActionsOnMailsByInput = purebredTmuxSession "perform bulk labeling on mails by editor" $
  \step -> do
    startApplication

    step "navigate to thread with two mails"
    sendKeys "Down" (Substring "2 of 5")
    sendKeys "Down" (Substring "3 of 5")
    sendKeys "Enter" (Substring "Lorem ipsum dolor sit amet")

    step "toggle first mail"
    sendKeys "*" (Regex $ selectedListItem <> "Feb'17.*WIP Refactor")

    step "toggle second mail"
    -- toggled *and* currently selected item
    sendKeys "*" (Regex $ buildAnsiRegex [] [] ["43"] <> "Feb'17.*Re: WIP Refactor")

    step "open mail tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))
      >>= put
    assertSubstringS "Tag 2 marked messages"

    -- guard against a case in which mails are already tagged with our test tag
    assertConditionS (Not (Substring "testTag"))

    step "add new tag"
    sendLine "+testTag" (
      Regex (
          "testTag"
          -- first list item starting with the tag
          <> buildAnsiRegex [] ["34"] [] <> "[[:space:]]+WIP Refactor[[:space:]]+\n"
          -- next mail/list item
          <> buildAnsiRegex [] ["37"] ["43"] <> "Feb'17.*testTag"
          <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+Re: WIP Refactor"
          )
      ) >>= put

    -- Editor is not displayed any more
    assertConditionS (Not (Substring "Labels:"))
    -- Every toggled list item is now untoggled
    assertConditionS (Not (Substring "Marked"))
    assertConditionS (Not (Substring " marked"))



testBulkActionsOnThreadsByInput :: PurebredTestCase
testBulkActionsOnThreadsByInput = purebredTmuxSession "perform bulk labeling on threads by editor" $
  \step -> do
    startApplication

    step "Toggle two thread items"
    sendKeys "*" (Regex $ toggledListItem <> "Aug.*Testmail with whitespace in the subject")
    -- The previous line has the same colour, so start colour matching from the first line
    sendKeys "*" (Regex $ toggledListItem <> "Aug.*in the subject.*[[:space:]][[:space:]]Aug.*This is Purebred")

    step "open thread tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))
      >>= put
    assertSubstringS "Tag 2 marked threads"

    -- guard against a case in which mails are already tagged with our test tag
    assertConditionS (Not (Substring "testTag"))

    step "add tag"
    sendLine "+testTag" (
      Regex (
          "testTag"
          <> buildAnsiRegex [] ["37"] []
          <> "[[:space:]]+Testmail with whitespace in the subject[[:space:]]*\n"
          <> buildAnsiRegex [] ["34"] [] <> "Aug'17.*testTag"
          <> buildAnsiRegex [] ["34"] [] <> "[[:space:]]+This is Purebred[[:space:]]+\n"
          )
      ) >>= put
    assertConditionS (Not (Substring " marked"))
    


testBulkActionsOnThreadsByKeybinding :: PurebredTestCase
testBulkActionsOnThreadsByKeybinding =
  purebredTmuxSession "perform bulk labeling on threads by keybinding" $
  \step -> do
    startApplication

    step "Toggle thread and list cursor moves to next list item"
    sendKeys "*" (Regex $ toggledListItem <> "Aug'17.*whitespace in the subject[[:space:]]+\n")
      >>= assertRegex (
        -- current selection
        buildAnsiRegex [] ["30"] ["43"] <> "Aug'17 rjoost@url.use.*This is Purebred[[:space:]]+\n"
        -- unselected rest
        <> newListItem <> "Feb'17.*WIP Refactor"
      )

    step "Toggle thread and list cursor moves to next list item"
    sendKeys "*" (Regex $ selectedListItem <> "Feb'17.*WIP Refactor")

    step "Tag toggled list items using key binding"
    sendKeys "a" (Substring "New: 4")
      -- untoggled
      >>= assertRegex (buildAnsiRegex [] ["37"] [] <> "Aug'17.*whitespace in the subject[[:space:]]+\n")


testShowsInvalidTaggingInput :: PurebredTestCase
testShowsInvalidTaggingInput = purebredTmuxSession "shows errors when tagging" $
  \step -> do
    startApplication

    step "start tagging"
    sendKeys "`" (Regex ("Labels: " <> buildAnsiRegex [] ["37"] []))

    step "enter invalid tag input"
    sendKeys "=," (Substring "Failed reading: unexpected ',' at offset 1")

    step "clear"
    sendKeys "BSpace" (Regex ("Labels: " <> buildAnsiRegex [] ["37"] [] <> "="))

    step "exit editor"
    sendKeys "C-g" (Substring "Query")

    step "open thread"
    sendKeys "Enter" (Substring "Testmail with whitespace")

    step "start tagging"
    sendKeys "`" (Regex ("Labels: " <> buildAnsiRegex [] ["37"] []))

    step "enter invalid tag input"
    sendKeys "=," (Substring "Failed reading: unexpected ',' at offset 1")

    step "clear"
    sendKeys "BSpace" (Regex ("Labels: " <> buildAnsiRegex [] ["37"] [] <> "="))


testRejectsInvalidTaggingInputOnEnter :: [PurebredTestCase]
testRejectsInvalidTaggingInputOnEnter =
  [ purebredTmuxSession ("rejects invalid " <> scope <> " tags on Enter") $
      \step -> do
        startApplication
        sendKeys openKeys (Substring status)
        sendKeys "`" (Substring prompt)

        step "submit invalid tags without waiting for debounced validation"
        sendKeys "=,\r" (Substring "Failed reading: unexpected ',' at offset 1") >>= put
        assertRegexS ("Labels: " <> buildAnsiRegex [] ["37"] [] <> "=,")

        step "correct the tags in the still-focused editor"
        sendKeys "BSpace" (Regex ("Labels: " <> buildAnsiRegex [] ["37"] [] <> "="))
        sendKeys "+validationTag\r" (Not (Substring "Labels:")) >>= put
        assertSubstringS "validationTag"
        assertConditionS (Not (Substring "Failed reading"))
  | (scope, openKeys, status, prompt) <-
      [ ("thread", "1", "Thread 1 of 5", "Tag current thread")
      , ("mail", "Enter", "Message 1 of 1", "Tag current message")
      ]
  ]


testUpdatesReadState :: PurebredTestCase
testUpdatesReadState = purebredTmuxSession "updates read state for mail and thread" $
  \step -> do
    startApplication

    findMail step "subject:WIP Refactor"

    step "view unread mail in thread"
    sendKeys "Enter" (Substring "WIP Refactor")

    step "view next unread in thread"
    sendKeys "Down" (Substring "2 of 2")

    step "go back to thread list which is now read"
    sendKeys "q" (Regex (buildAnsiRegex [] ["30"] ["43"] <> T.encodeUtf8 "Feb'17[[:space:]]Róman[[:space:]]Joost[[:space:]]+\\(2\\)"))

    step "set one mail to unread"
    sendKeys "Enter" (Substring "Beginning of large text")
    sendKeys "t" $ Regex $
      "I"
      <> "[[:space:]]"
      <> "Re: WIP Refactor[[:space:]]+"
      <> buildAnsiRegex [] ["34"] ["49"]

    step "returning to thread list shows entire thread as unread"
    sendKeys "q" $ Regex $
      "I"
      <> "[[:space:]]"
      <> "WIP Refactor[[:space:]]"


testManageTagsOnMails :: PurebredTestCase
testManageTagsOnMails = purebredTmuxSession "manage tags on mails" $
  \step -> do
    startApplication

    step "view mail in thread"
    sendKeys "Enter" (Substring "Testmail")

    step "focus command to show mail tags"
    sendKeys "`" (Regex (buildAnsiRegex [] ["37"] []))

    step "enter new tag"
    sendLine "+inbox +foo +bar" (Regex ("foo"
                             <> buildAnsiRegex [] ["30"] []
                             <> "[[:space:]]"
                             <> buildAnsiRegex [] ["36"] []
                             <> "bar"))
      >>= assertSubstring "This is a test mail"

    step "go back to list of threads"
    sendKeys "Escape" (Substring "Thread ")

    -- find newly tagged mail
    step "focus tag search"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))
    sendKeys "C-u" (Regex (buildAnsiRegex [] ["37"] []))

    step "enter tag to search `foo and bar`"
    sendLine "tag:foo and tag:bar" (Substring "tag:foo and tag:bar")

    step "view mail in thread"
    sendKeys "Enter" (Substring "Testmail")

    step "attempt to add a new tag"
    sendKeys "`" (Regex (buildAnsiRegex [] ["37"] []))

    step "cancel tagging and expect old UI"
    -- instead of asserting the absence of the tagging editor, we assert the
    -- last visible "item" in the UI followed by whitespace.
    sendKeys "Escape" (Regex "This is a test mail for purebred[[:space:]]+$")


testManageTagsOnThreads :: PurebredTestCase
testManageTagsOnThreads = purebredTmuxSession "manage tags on threads" $
  \step -> do
    startApplication

    -- setup: tag the mails in the thread with two different tags and then
    -- tag the thread as a whole with a new tag. All mails should keep their
    -- distinct tags, while having received a new tag.
    step "navigate to thread"
    sendKeys "Down" (Substring "2 of 5")
    sendKeys "Down" (Substring "3 of 5")

    step "show thread mails"
    sendKeys "Enter" (Substring "Message ")

    step "open mail tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))

    step "add new tag"
    sendLine "+archive" (Substring "archive")

    step "move to second mail"
    sendKeys "Down" (Substring "2 of 2")

    step "open mail tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))

    step "add new tag"
    sendLine "+replied -inbox" (Substring "r")

    step "thread tags shows new tags"
    sendKeys "Escape" $ Regex $
      "r"  -- replied
      <> "[[:space:]]"
      <> buildAnsiRegex [] ["36"] [] <> "archive" <> buildAnsiRegex [] ["30"] []

    step "open thread tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))

    step "remove tag"
    -- "cheating" here a bit, since just invoking tmux with sending literally
    -- "-only" will fail due to tmux parsing it as an argument, but the mail is
    -- already tagged with "thread" so the additional adding won't do anything
    sendLine "+thread" $ Regex $
      "r"  -- replied
      <> "[[:space:]]"
      <> buildAnsiRegex [] ["36"] [] <> "archive" <> buildAnsiRegex [] ["30"] []
      <> "[[:space:]]"
      <> buildAnsiRegex [] ["36"] [] <> "thread" <> buildAnsiRegex [] ["30"] []

    step "show thread mails"
    sendKeys "Enter" (Substring "Message ")

    step "second mail shows old tag"
    sendKeys "Escape" $ Regex $
      "r"  -- replied
      <> "[[:space:]]"
      <> buildAnsiRegex [] ["36"] [] <> "archive" <> buildAnsiRegex [] ["30"] []
      <> "[[:space:]]"
      <> buildAnsiRegex [] ["36"] [] <> "thread" <> buildAnsiRegex [] ["30"] []
      <> "[[:space:]]WIP Refactor"

    step "open thread tag editor"
    sendKeys "`" (Regex ("Labels:." <> buildAnsiRegex [] ["37"] []))

    step "abort editing"
    sendKeys "Escape" (Substring "Query")


testSetsMailToRead :: PurebredTestCase
testSetsMailToRead = purebredTmuxSession "user can toggle read tag" $
  \step -> do
    startApplication

    step "open thread"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "first unread mail is opened"
    sendKeys "Escape" (Substring "Thread ")
      >>= assertRegex (buildAnsiRegex [] ["30"] [] <> ".*Testmail")

    step "show mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "toggle single mail back to unread (bold again)"
    sendKeys "t" (Regex (buildAnsiRegex [] ["37"] [] <> ".*Testmail"))
