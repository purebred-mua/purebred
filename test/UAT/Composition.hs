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

module UAT.Composition
  ( testAbortsCompositionIfEditorExits
  , testCursorPositionedEndOnReply
  , testDiscardsMail
  , testEditAsNewDecodesNonASCIIHeaders
  , testEditingMailHeaders
  , testFromAddressIsProperlyReset
  , testGroupReply
  , testKeepDraftMail
  , testReloadsThreadListAfterReply
  , testRepliesToMailSuccessfully
  , testReplyRendersNonASCIIHeadersCorrectly
  , testSendFailureHandling
  , testSendMail
  , testSenderAttachmentReply
  , testShowsInvalidCompositionInput
  , testUserCanAbortMailComposition
  ) where

import UAT.Common

import Data.Char (chr)
import System.FilePath.Posix ((</>))
import Data.List (sort)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as T
import Control.Monad.IO.Class (liftIO)

import Control.Lens (view)
import Data.MIME
  ( defaultCharsets, headerFrom, headerTo, headerCC, headerBCC, headerSubject )
import System.Directory (listDirectory)
import System.Process.Typed (byteStringInput, proc, readProcess_, setStdin)
import Test.Tasty.HUnit (assertEqual, assertFailure)
import Test.Tasty.Tmux


testAbortsCompositionIfEditorExits :: PurebredTestCase
testAbortsCompositionIfEditorExits = purebredTmuxSession "aborts composition if editor exits abnormally" $
  \step -> do
    setEnvVarInSession "EDITOR" "doesnotexistFoo"
    startApplication

    step "start composition"
    sendKeys "m" (Substring "From")

    step "accept default"
    sendKeys "Enter" (Substring "To")

    step "enter to: email"
    sendLine "user@to.test" (Substring "Subject")

    step "enter subject"
    sendLine "Draft mail subject" (Substring "Editor exited abnormally")

    -- check reply
    step "Navigate second mail"
    sendKeys "Down" (Substring "Item 2 of 5")

    step "View mail"
    sendKeys "Enter" (Substring "HOLY PUREBRED")

    step "reply to mail"
    sendKeys "r" (Substring "Editor exited abnormally")

    -- mail composition from mail view
    step "start composition from mail view"
    sendKeys "f" (Substring "To:")

    step "accept default"
    sendKeys "Enter" (Substring "Editor exited abnormally")

    step "back to thread list"
    sendKeys "Escape" (Substring "Item 2 of 5")

-- https://github.com/purebred-mua/purebred/issues/395

testReloadsThreadListAfterReply :: PurebredTestCase
testReloadsThreadListAfterReply = purebredTmuxSession "reloads list of threads" $
  \step -> do
    startApplication

    step "focus query editor"
    sendKeys ":" (Regex ("Query: " <> buildAnsiRegex [] ["37"] [] <> "tag:inbox"))
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "query for receiver"
    sendLine "to:frase" (Substring "Item 1 of 2")

    step "view mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "compose as new"
    sendKeys "e" (Substring "Testmail with whitespace in the subject")

    step "navigate to latest attachment"
    sendKeys "Down" (Substring "Item 2 of 2") >>= put
    assertSubstringS "text/html"

    step "Remove HTML part"
    sendKeys "D" (Not (Substring "text/html")) >>= put
    assertSubstringS "Item 1 of 1"

    step "send mail"
    sendKeys "y" (Substring "Item 1 of 2")

    step "check current first mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred") >>= put

    assertSubstringS "Date: Thu, 17 Aug"

    step "update list of threads"
    sendKeys "Escape" (Substring "Item 1 of 2")
    sendKeys ":" Unconditional
    sendKeys "Enter" (Substring "Item 1 of 3")

    step "open first mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")



testCursorPositionedEndOnReply :: PurebredTestCase
testCursorPositionedEndOnReply = purebredTmuxSession "cursor positioned on EOL when replying" $
  \step -> do
    startApplication

    step "pick first mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "start replying"
    sendKeys "r" (Substring "> This is a test mail for purebred")

    step "exit vim"
    sendKeys ": x\r" (Substring "Attachments")

    step "focus from field"
    sendKeys "f" (Regex $ "From: " <> buildAnsiRegex [] ["37"] [] <> "\"Joe Bloggs\" <joe@foo.test>")
    sendKeys ", fromuser@foo.test\r" (Substring $ "From: "
                                      <> "\"Joe Bloggs\" <joe@foo.test>, fromuser@foo.test")

    step "user can change to header"
    sendKeys "t" (Regex $ "To: " <> buildAnsiRegex [] ["37"] [] <> "frase@host.example")

    step "append an additional from email"
    sendKeys ", touser@foo.test\r" (Substring "To: frase@host.example, touser@foo.test")

    step "change subject"
    sendKeys "s" (Regex $ "Subject: " <> buildAnsiRegex [] ["37"] [] <> ".*subject[[:space:]]+$")

    step "enter subject"
    sendKeys " appended\r" (Substring "Subject: Re: Testmail with whitespace in the subject appended")



testShowsInvalidCompositionInput :: PurebredTestCase
testShowsInvalidCompositionInput = purebredTmuxSession "shows errors when composing" $
  \step -> do
    startApplication
    step "start composition"
    sendKeys "m" (Substring "From")

    step "trigger error"
    sendKeys "<" (Substring "Failed reading")

    step "continue"
    sendKeys "BSpace" (Substring "Purebred: (0,27)")
    sendKeys "Enter" (Substring "To:")

    step "trigger error"
    sendKeys "," (Substring "Failed reading")

    step "continue"
    sendKeys "BSpace" (Substring "Purebred: (0,0)")
    sendKeys "Enter" (Substring "Subject:")

    step "leave empty subject"
    sendKeys "Enter" (Substring "~")

    step "enter mail body"
    sendKeys "iThis is a test body" (Substring "body")

    step "exit insert mode in vim"
    sendKeys "Escape" (Substring "body")

    step "exit vim"
    sendKeys ": x\r" (Substring "text/plain")

    step "focus from field"
    sendKeys "f" (Regex $ "From:[[:space:]]"
                  <> buildAnsiRegex [] ["37"] []
                  <> "\"Joe Bloggs\" <joe@foo.test>")

    step "trigger error"
    sendKeys "," (Substring "Failed reading: unexpected ',' at offset 27")

    step "abort editing"
    sendKeys "C-g" (Substring "ComposeView-Attachments")

    step "focus to field"
    sendKeys "t" (Regex $ "To:[[:space:]]" <> buildAnsiRegex [] ["37"] [])

    step "trigger error"
    sendKeys "," (Substring "Failed reading")

    step "abort editing"
    sendKeys "C-g" (Substring "ComposeView-Attachments")
  


testDiscardsMail :: PurebredTestCase
testDiscardsMail = purebredTmuxSession "discards draft mail" $
  \step -> do
    startApplication

    composeNewMail step

    step "abort composition"
    sendKeys "Escape" (Substring "Keep draft?")

    step "choose Discard"
    sendKeys "Tab" (Substring "Discard")

    step "confirm discard"
    sendKeys "Enter" (Substring "Testmail")

    step "no draft mail exists in Maildir"
    maildir <- view envMaildir
    assertFileAmountInMaildir (maildir </> "Drafts" </> "new") 0


testKeepDraftMail :: PurebredTestCase
testKeepDraftMail = purebredTmuxSession "compose mail from draft" $
  \step -> do
    startApplication

    composeNewMail step

    step "abort composition"
    sendKeys "q" (Substring "Keep draft?")

    step "confirm Keep"
    sendKeys "Enter" (Substring "Draft saved")

    step "assert draft exists"
    maildir <- view envMaildir
    assertFileAmountInMaildir (maildir </> "Drafts" </> "new") 1

    step "search for draft"
    sendKeys ":" (Regex ("Query: " <> buildAnsiRegex [] ["37"] [] <> "tag:inbox"))
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "enter new tag"
    sendLine "tag:draft" (Substring "Item 1 of 1")

    step "view mail"
    sendKeys "Enter" (Substring "Draft mail subject")

    step "edit as new"
    sendKeys "e" (Regex "From: \"Joe Bloggs\" <joe@foo.test>") >>= put

    assertSubstringS "To: user@to.test"
    assertSubstringS "Subject: Draft mail subject"

    step "assert draft has been removed"
    mdir <- view envMaildir
    assertFileAmountInMaildir (mdir </> "Drafts" </> "new") 0

    step "send mail"
    sendKeys "y" (Substring "Query")

    testdir <- view envConfigDir
    let fpath = testdir </> "sentMail"
    contents <- liftIO $ B.readFile fpath
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr "This is a test body" decoded


testEditingMailHeaders :: PurebredTestCase
testEditingMailHeaders = purebredTmuxSession "user can edit mail headers" $
  \step -> do
    startApplication

    step "start composition"
    sendKeys "m" (Substring "From")

    step "accept default"
    sendKeys "Enter" (Substring "To")

    step "enter to: email"
    sendLine "user@to.test" (Substring "Subject")

    step "leave default"
    sendKeys "Enter" (Substring "~")

    step "enter mail body"
    sendKeys "iThis is a test body" (Substring "body")

    step "exit insert mode in vim"
    sendKeys "Escape" (Substring "body")

    step "exit vim"
    sendLine ": x" (Substring "text/plain")
      >>= assertSubstring "From: \"Joe Bloggs\" <joe@foo.test>"

    step "user can change from header"
    sendKeys "f" (Regex $ "From: " <> buildAnsiRegex [] ["37"] [] <> "\"Joe Bloggs\" <joe@foo.test>")

    let lastLineIsStatusLine = Regex "Purebred:.*ComposeView-Attachments[[:space:]]+$^$"
    step "append an email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "From: \"Joe Bloggs\" <joe@foo.test>, testuser@foo.test"

    step "user can change to header"
    sendKeys "t" (Regex $ "To: " <> buildAnsiRegex [] ["37"] [] <> "user@to.test")

    step "append an additional from email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "To: user@to.test, testuser@foo.test"

    step "user can add cc header"
    sendKeys "c" (Substring "Cc")

    step "enter cc: email"
    sendLine "user@cc.test" lastLineIsStatusLine
      >>= assertSubstring "Cc: user@cc.test"

    step "user can change cc header"
    sendKeys "c" (Regex $ "Cc: " <> buildAnsiRegex [] ["37"] [] <> "user@cc.test")

    step "append an additional from email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "Cc: user@cc.test, testuser@foo.test"

    step "user can add bcc header"
    sendKeys "b" (Substring "Bcc")

    step "enter bcc: email"
    sendLine "user@bcc.test" lastLineIsStatusLine
      >>= assertSubstring "Bcc: user@bcc.test"

    step "user can change bcc header"
    sendKeys "b" (Regex $ "Bcc: " <> buildAnsiRegex [] ["37"] [] <> "user@bcc.test")

    step "append an additional from email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "Bcc: user@bcc.test, testuser@foo.test"

    step "change subject"
    sendKeys "s" (Regex $ "Subject: " <> buildAnsiRegex [] ["37"] [] <> "")

    step "enter subject"
    sendLine "foo subject" lastLineIsStatusLine
      >>= assertSubstring "Subject: foo subject"


testRepliesToMailSuccessfully :: PurebredTestCase
testRepliesToMailSuccessfully = purebredTmuxSession "replies to mail successfully" $
  \step -> do
    let subject = "Testmail with whitespace in the subject"
    testdir <- view envConfigDir
    startApplication

    step "pick first mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred") >>= put

    assertSubstringS "From: <frase@host.example>"
    assertSubstringS "To: <roman@host.example>"
    assertSubstringS ("Subject: " <> subject)

    step "start replying"
    sendKeys "r" (Substring "> This is a test mail for purebred")

    step "exit vim"
    sendLine ": x" (Substring "Attachments") >>= put

    assertRegexS "From: \"Joe Bloggs\" <joe@foo.test>[[:space:]]+$"
    assertSubstringS "To: frase@host.example"
    assertRegexS "Cc:[[:space:]]*$"  -- Cc should be empty
    assertSubstringS ("Subject: Re: " <> subject)

    -- https://github.com/purebred-mua/purebred/issues/379
    step "edit the mail one more time"
    sendKeys "e" (Substring "> This is a test mail for purebred")

    step "insert body"
    sendKeys "oThis is more information" (Substring "This is more information")
    sendKeys "Escape" Unconditional

    step "exit vim"
    sendLine ": x" (Substring "Item 1 of 1")

    step "send mail"
    sendKeys "y" (Substring "Query")

    let fpath = testdir </> "sentMail"
    contents <- liftIO $ B.readFile fpath
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr ("Subject: Re: " <> subject) decoded
    assertSubstr "From: \"Joe Bloggs\" <joe@foo.test>" decoded
    assertSubstr "To: frase@host.example" decoded
    assertSubstr "> This is a test mail for purebred" decoded


testFromAddressIsProperlyReset :: PurebredTestCase
testFromAddressIsProperlyReset = purebredTmuxSession "from address is reset to configured identity" $
  \step -> do
    startApplication

    step "Start composing"
    sendKeys "m" (Substring "Joe Bloggs")

    step "abort editing"
    sendKeys "Escape" (Substring "tag:inbox")

    step "Start composing again"
    sendKeys "m" (Substring "Joe Bloggs")


testUserCanAbortMailComposition :: PurebredTestCase
testUserCanAbortMailComposition =
  purebredTmuxSession "user can abort composing mail" $
        \step -> do
            startApplication

            composeNewMail step

            step "abort mail"
            sendKeys "q" (Substring "Keep draft?")

            step "choose discard"
            -- TODO: buildAnsiRegex will cause the generated Regex not
            -- to match. Maybe not \\s+ even though raw it looks like
            -- there is white space?
            -- see https://github.com/purebred-mua/tasty-tmux/issues/8
            sendKeys "Tab" (Substring "Discard")

            step "confirm discard"
            sendKeys "Enter" (Substring "Testmail")

            step "start composition again"
            sendKeys "m" (Substring "From")
            sendKeys "Enter" (Regex ("To:[[:space:]]" <> buildAnsiRegex [] ["37"] []))

            step "enter to: email"
            sendKeys "new@second.test\r" (Regex ("Subject:[[:space:]]" <> buildAnsiRegex [] ["37"] []))

            step "enter subject"
            sendKeys "test subject\r" (Regex "~[[:space:]]+")

            step "enter mail body"
            sendKeys "iThis is my second mail" Unconditional

            step "exit insert mode in vim"
            sendKeys "Escape" Unconditional

            step "exit vim"
            sendKeys ": x\r" (Substring "text/plain") >>= put

            assertSubstringS "To: new@second.test"
            assertSubstringS "Subject: test subject"

            step "edit body"
            sendKeys "e" (Regex "This is my second mail[[:space:]]+")



testSendMail :: PurebredTestCase
testSendMail =
  purebredTmuxSession "sending mail successfully" $
        \step -> do
          testdir <- view envConfigDir
          mdir <- view envMaildir
          startApplication
          composeNewMail step

          step "user can re-edit body"
          sendKeys "e" (Substring "This is a test body")

          step "Writes more text"
          sendKeys "i. More text" (Substring "text")

          step "exit insert mode in vim"
          sendKeys "Escape" (Substring "body")

          step "exit vim"
          sendKeys ": x\r" (Regex ("text/plain; charset=us-ascii[[:space:]]" <> buildAnsiRegex [] ["34"] ["49"] <> "[[:space:]]+"))

          -- pre-check before we sent:
          --   * Drafts is empty before sending
          --   * Sent folder doesn't exist yet
          --
          step "Drafts is empty before sending"
          assertFileAmountInMaildir (mdir </> "Drafts" </> "new") 0

          step "Sent folder doesn't exist yet"
          files <- liftIO $ listDirectory mdir
          liftIO $
            assertEqual
            "expected no maildir directories"
            (sort ["Drafts", ".notmuch", "notmuch-config", "new", "cur"])
            (sort files)

          step "send mail and go back to threads"
          sendKeys "y" (Regex ("Query:[[:space:]]" <> buildAnsiRegex [] ["34"] [] <> "tag:inbox"))

          -- check that the sent mail can be parsed without errors
          step "parse mail with purebred-email"
          assertMailSuccessfullyParsed (testdir </> "sentMail")

          -- check that the sent mail is indexed
          step "focus query"
          sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

          step "delete all input"
          sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] []))

          step "enter sent tags"
          sendLine "tag:sent" (Substring "Draft mail subject")


          -- check that a copy of the sent mail has been copied to our Maildir
          step "Drafts directory is empty"
          assertFileAmountInMaildir (mdir </> "Drafts" </> "new") 0

          step "Sent directory has a new entry"
          assertFileAmountInMaildir (mdir </> "Sent" </> "cur") 1


testSendFailureHandling :: PurebredTestCase
testSendFailureHandling =
  purebredTmuxSession "send failure does not lose mail" $ \step -> do
    mdir <- view envMaildir
    setEnvVarInSession "PUREBRED_SEND_FAIL" "1"
    startApplication
    composeNewMail step

    step "send mail attempt #1 fails"
    sendKeys "y" (Substring "PUREBRED_SEND_FAIL")

    step "compose view remains active"
    assertSubstringS "From: \"Joe Bloggs\" <joe@foo.test>"

    step "Sent folder doesn't exist yet"
    files <- liftIO $ listDirectory mdir
    liftIO $
      assertEqual
      "expected no maildir directories"
      (sort ["Drafts", ".notmuch", "notmuch-config", "new", "cur"])
      (sort files)

    step "send mail attempt #2 succeeds"
    sendKeys "y" (Regex ("Query:[[:space:]]" <> buildAnsiRegex [] ["34"] [] <> "tag:inbox"))

    -- check that the sent mail is indexed
    step "focus query"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

    step "delete all input"
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] []))

    step "enter sent tags"
    sendLine "tag:sent" (Substring "Draft mail subject")

    step "Sent directory has a new entry"
    assertFileAmountInMaildir (mdir </> "Sent" </> "cur") 1


testReplyRendersNonASCIIHeadersCorrectly :: PurebredTestCase
testReplyRendersNonASCIIHeadersCorrectly =
  purebredTmuxSession "reply to msg w/ utf8 From; mailbox renders properly" $ \step -> do
    startApplication
    step "focus search edit"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

    step "delete all input"
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "search for msg <1234@url>"
    sendLine "id:1234@url" (Substring "Item 1 of 1")

    step "open thread"
    sendKeys "Enter" (Substring "Beginning of large text")

    step "start replying"
    sendKeys "r" (Substring "> Beginning of large text")

    step "exit vim"
    sendLine ": x" (Substring "Attachments") >>= put
    assertRegexS $ T.encodeUtf8 "To: \"Róman Joost\" <roman@bromeco.de>"


testEditAsNewDecodesNonASCIIHeaders :: PurebredTestCase
testEditAsNewDecodesNonASCIIHeaders =
  purebredTmuxSession "edit as new decodes non-ASCII headers" $ \step -> do
    notmuchcfg <- view envNotmuchConfig
    let original = B.unlines
          [ "From: =?utf-8?B?UsOzbWFu?= Joost <from@example.test>"
          , "To: =?utf-8?Q?R=C3=B3man_Joost?= <to@example.test>"
          , "Cc: =?utf-8?B?UsOzbWFu?= Joost <cc@example.test>"
          , "Bcc: =?utf-8?Q?R=C3=B3man_Joost?= <bcc@example.test>"
          , "Subject: =?utf-8?Q?R=C3=A9sum=C3=A9?="
          , "Message-ID: <edit-as-new-utf8@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , "Edit as new with encoded headers"
          ]
    _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
      proc "notmuch" ["--config=" <> notmuchcfg, "insert", "--folder", "utf8", "--create-folder"]
    startApplication
    findMail step "id:edit-as-new-utf8@example.test"

    step "open mail"
    sendKeys "Enter" (Substring "Edit as new with encoded headers")

    step "edit as new"
    sendKeys "e" (Substring "ComposeView-Attachments") >>= put
    assertSubstringS $ T.encodeUtf8 "From: \"Róman Joost\" <from@example.test>"
    assertSubstringS $ T.encodeUtf8 "To: \"Róman Joost\" <to@example.test>"
    assertSubstringS $ T.encodeUtf8 "Cc: \"Róman Joost\" <cc@example.test>"
    assertSubstringS $ T.encodeUtf8 "Bcc: \"Róman Joost\" <bcc@example.test>"
    assertSubstringS $ T.encodeUtf8 "Subject: Résumé"

    step "send mail"
    sendKeys "y" (Substring "Query")
    testdir <- view envConfigDir
    sent <- liftIO $ B.readFile (testdir </> "sentMail")
    liftIO $ case (parseMail original, parseMail sent) of
      (Right expected, Right actual) -> do
        assertEqual "From" (view (headerFrom defaultCharsets) expected) (view (headerFrom defaultCharsets) actual)
        assertEqual "To" (view (headerTo defaultCharsets) expected) (view (headerTo defaultCharsets) actual)
        assertEqual "Cc" (view (headerCC defaultCharsets) expected) (view (headerCC defaultCharsets) actual)
        assertEqual "Bcc" (view (headerBCC defaultCharsets) expected) (view (headerBCC defaultCharsets) actual)
        assertEqual "Subject" (view (headerSubject defaultCharsets) expected)
          (Text.stripEnd <$> view (headerSubject defaultCharsets) actual)
      (Left err, _) -> assertFailure $ "original message: " <> err
      (_, Left err) -> assertFailure $ "sent message: " <> err


testGroupReply :: PurebredTestCase
testGroupReply =
  purebredTmuxSession "group reply Cc's recipients of parent" $ \step -> do
    startApplication
    step "focus search edit"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

    step "delete all input"
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "search for msg <20170817035004.55C4580B8F@host.example>"
    sendLine "id:20170817035004.55C4580B8F@host.example" (Substring "Item 1 of 1")

    step "open thread"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "start replying"
    sendKeys "g" (Substring "> This is a test mail for purebred")

    step "exit vim"
    sendLine ": x" (Substring "Attachments") >>= put
    assertRegexS $ T.encodeUtf8 "To: frase@host.example"
    assertRegexS $ T.encodeUtf8 "Cc: roman@host.example, joe@host.example"


testSenderAttachmentReply :: PurebredTestCase
testSenderAttachmentReply =
  purebredTmuxSession "reply uses specific entity" $ \step -> do
    startApplication
    step "focus search edit"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

    step "delete all input"
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "search for multipart message"
    sendLine "multipart/mixed" (Substring "Item 1 of 1")

    step "open thread"
    sendKeys "Enter" (Substring "Hello, this is a plain text version with a different body")

    step "show attachments"
    sendKeys "v" (Substring "Attachments")

    step "reply and expect first attachment quoted in reply"
    sendKeys "r" (Substring "Hello, this is a different sentence in the main body")
