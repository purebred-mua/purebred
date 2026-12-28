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
  , testEditAsNewDecodingFailureStaysInMailView
  , testInboxEditAsNew
  , testEditingMailHeaders
  , testFromAddressIsProperlyReset
  , testGroupReply
  , testKeepDraftMail
  , testKeepDraftPreservesCompositionOnFailure
  , testKeepDraftPreservesInvalidAddresses
  , testKeepDraftPreservesUnicodeAddresses
  , testDraftSurvivesCrashAndReediting
  , testResumedDraftSurvivesFailedSend
  , testResumedDraftSurvivesFailedSave
  , testDiscardsResumedDraft
  , testDraftPathDisplay
  , testConfiguredDraftFolder
  , testRejectsInvalidCompositionInputOnEnter
  , testRejectsInvalidGatheredInputOnEnter
  , testReloadsThreadListAfterReply
  , testRepliesToMailSuccessfully
  , testReplyPreservesThreadingHeaders
  , testReplyPreservesThreadingHeadersWithAttachment
  , testReplyMarksOriginalRepliedAfterSend
  , testReplyDraftMarksOriginalRepliedAfterSend
  , testReplyTagPreservesChangesAndSupportsUndoRedo
  , testReplyRendersNonASCIIHeadersCorrectly
  , testSendFailureHandling
  , testSendMail
  , testSendAllowsRecipientOnlyMessages
  , testSendRejectsInvalidAddresses
  , testSenderAttachmentReply
  , testShowsInvalidCompositionInput
  , testUserCanAbortMailComposition
  , testEditorPaste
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
import Control.Monad (when)

import Control.Lens (at, view)
import Data.MIME
  ( defaultCharsets, headers, headerFrom, headerTo, headerCC, headerBCC, headerSubject )
import System.Directory
  ( createDirectory, doesDirectoryExist, doesFileExist, listDirectory, removeFile, renameDirectory )
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process.Typed
  ( byteStringInput, proc, readProcess_, readProcessStdout_, setStdin )
import Test.Tasty.HUnit (assertEqual, assertFailure)
import Test.Tasty.Tmux


testEditorPaste :: PurebredTestCase
testEditorPaste =
  purebredTmuxSession "bracketed paste in a header editor does not send mail" $
  \step -> do
    startApplication
    composeNewMail step
    sendKeys "s" (Substring "Compose: Subject")
    sendKeys "C-u" Unconditional

    step "paste after returning from the external editor"
    pasteText "pasted\r\n\t\n\ESC\BEL\ETX\NAK\DELy"
    sendKeys "x" (Substring "pasted    yx") >>= put
    assertSubstringS "Compose: Subject"

    step "accept the pasted subject with a separately typed Enter"
    sendKeys "Enter" (Substring "Compose | Part") >>= put
    assertSubstringS "Subject: pasted    yx"
    assertSubstringS "text/plain"
    confdir <- view envConfigDir
    sent <- liftIO $ doesFileExist (confdir </> "sentMail")
    liftIO $ assertEqual "paste did not invoke the send command" False sent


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
    sendKeys "Down" (Substring "2 of 5")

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
    sendKeys "Escape" (Substring "2 of 5")

-- https://github.com/purebred-mua/purebred/issues/395

testReloadsThreadListAfterReply :: PurebredTestCase
testReloadsThreadListAfterReply = purebredTmuxSession "reloads list of threads" $
  \step -> do
    startApplication

    step "focus query editor"
    sendKeys ":" (Regex ("Query: " <> buildAnsiRegex [] ["37"] [] <> "tag:inbox"))
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "query for receiver"
    sendLine "to:frase" (Substring "1 of 2")

    step "view mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "compose as new"
    sendKeys "e" (Substring "Testmail with whitespace in the subject")

    step "navigate to latest attachment"
    sendKeys "Down" (Substring "2 of 2") >>= put
    assertSubstringS "text/html"

    step "Remove HTML part"
    sendKeys "D" (Not (Substring "text/html")) >>= put
    assertSubstringS "1 of 1"

    step "send mail"
    sendKeys "y" (Substring "1 of 2")

    step "check current first mail"
    sendKeys "Enter" (Substring "This is a test mail for purebred") >>= put

    assertSubstringS "Date: Thu, 17 Aug"

    step "update list of threads"
    sendKeys "Escape" (Substring "1 of 2")
    sendKeys ":" Unconditional
    sendKeys "Enter" (Substring "1 of 3")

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
    sendKeys "BSpace" (Substring "Compose: From")
    sendKeys "Enter" (Substring "To:")

    step "trigger error"
    sendKeys "," (Substring "Failed reading")

    step "continue"
    sendKeys "BSpace" (Substring "Compose: To")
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
    sendKeys "C-g" (Substring "Compose | Part")

    step "focus to field"
    sendKeys "t" (Regex $ "To:[[:space:]]" <> buildAnsiRegex [] ["37"] [])

    step "trigger error"
    sendKeys "," (Substring "Failed reading")

    step "abort editing"
    sendKeys "C-g" (Substring "Compose | Part")
  

testRejectsInvalidGatheredInputOnEnter :: PurebredTestCase
testRejectsInvalidGatheredInputOnEnter =
  purebredTmuxSession "rejects invalid gathered addresses on Enter" $ \step -> do
    startApplication
    sendKeys "m" (Substring "Compose: From")

    step "submit invalid From without waiting for debounced validation"
    -- Input and Enter go through one tmux call, with no intervening wait.
    sendKeys "<\r" (Substring "Failed reading") >>= put
    assertRegexS ("From: " <> buildAnsiRegex [] ["31"] []
      <> "\"Joe Bloggs\" <joe@foo.test><")

    step "correct From in place and advance to To"
    sendKeys "BSpace" (Substring "Compose: From")
    sendKeys "Enter" (Substring "Compose: To")

    step "submit invalid To without waiting for debounced validation"
    sendKeys "user@to.test,\r" (Substring "Failed reading") >>= put
    assertRegexS ("To: " <> buildAnsiRegex [] ["31"] [] <> "user@to.test,")
    assertConditionS (Not (Substring "Subject:"))

    step "correct To in place and advance to Subject"
    sendKeys "BSpace" (Substring "Compose: To")
    sendKeys "Enter" (Substring "Subject:")


testRejectsInvalidCompositionInputOnEnter :: [PurebredTestCase]
testRejectsInvalidCompositionInputOnEnter =
  [ purebredTmuxSession ("rejects invalid " <> field <> " on Enter when editing headers") $
      \step -> do
        setEnvVarInSession "VISUAL" "true"
        setEnvVarInSession "EDITOR" "true"
        startApplication

        step "compose a mail without an interactive editor"
        sendKeys "m" (Substring "Compose: From")
        sendKeys "Enter" (Substring "Compose: To")
        sendKeys "user@to.test\r" (Substring "Subject:")
        sendKeys "Draft mail subject\r" (Substring "text/plain")
        sendKeys key (Substring ("Compose: " <> B.pack field))

        step "submit invalid address without waiting for debounced validation"
        sendKeys (invalid <> "\r") (Substring "Failed reading") >>= put
        assertRegexS (B.pack field <> ": " <> buildAnsiRegex [] ["31"] []
          <> B.pack contents)

        step "correct the address in the still-focused editor"
        sendKeys "BSpace" (Substring ("Compose: " <> B.pack field))
        sendKeys "Enter" (Substring "Compose | Part") >>= put
        assertSubstringS (B.pack field <> ": " <> B.pack corrected)
        assertConditionS (Not (Substring "Failed reading"))
  | (field, key, invalid, contents, corrected) <-
      [ ("From", "f", "<", "\"Joe Bloggs\" <joe@foo.test><", "\"Joe Bloggs\" <joe@foo.test>")
      , ("To", "t", ",", "user@to.test,", "user@to.test")
      , ("Cc", "c", "user@cc.test,", "user@cc.test,", "user@cc.test")
      , ("Bcc", "b", "user@bcc.test,", "user@bcc.test,", "user@bcc.test")
      ]
  ]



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
    assertFileAmountInMaildir (maildir </> "Drafts" </> "cur") 0
    assertFileAmountInMaildir (maildir </> "Drafts" </> "new") 0
    assertFileAmountInMaildir (maildir </> "Drafts" </> "tmp") 0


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
    path <- liftIO $ singleDraftFile (maildir </> "Drafts")

    step "assert the saved draft records composition intent"
    saved <- liftIO $ B.readFile path
    liftIO $ case parseMail saved of
      Left err -> assertFailure $ "saved draft: " <> err
      Right msg -> assertEqual "draft has a nonempty composition intent header" True
        (maybe False (not . B.null . B.strip)
          (view (headers . at "x-purebred-composeintent") msg))

    step "search for draft"
    sendKeys ":" (Regex ("Query: " <> buildAnsiRegex [] ["37"] [] <> "tag:inbox"))
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "enter new tag"
    sendLine "tag:draft" (Substring "1 of 1")

    step "view mail"
    sendKeys "Enter" (Substring "Draft mail subject")

    step "edit as new"
    sendKeys "e" (Regex "From: \"Joe Bloggs\" <joe@foo.test>") >>= put

    assertSubstringS "To: user@to.test"
    assertSubstringS "Subject: Draft mail subject"

    step "assert resuming retains the draft until sending succeeds"
    resumedPath <- liftIO $ singleDraftFile (maildir </> "Drafts")
    liftIO $ assertEqual "resuming reuses the saved backing file" path resumedPath
    liftIO $ assertEqual "resuming leaves the saved bytes unchanged" saved =<< B.readFile path

    step "send mail"
    sendKeys "y" (Substring "Query")

    step "successful sending removes the backing draft"
    liftIO $ assertEqual "successful sending removes the backing draft" []
      =<< draftFiles (maildir </> "Drafts")

    testdir <- view envConfigDir
    let fpath = testdir </> "sentMail"
    contents <- liftIO $ B.readFile fpath
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr "This is a test body" decoded


testDraftSurvivesCrashAndReediting :: PurebredTestCase
testDraftSurvivesCrashAndReediting =
  purebredTmuxSession "draft lifecycle: edited body survives re-editing and a crash" $ \step -> do
    startApplication
    composeNewMail step
    maildir <- view envMaildir
    let drafts = maildir </> "Drafts"

    step "returning from the editor persists a complete recoverable draft"
    path <- liftIO $ singleDraftFile drafts
    assertMailSuccessfullyParsed path
    saved <- liftIO $ B.readFile path
    mapM_ (\expected -> assertSubstr expected (B.unpack saved))
      ["To: user@to.test", "Subject: Draft mail subject", "This is a test body"]

    step "re-editing updates the same backing file rather than creating another draft"
    sendKeys "e" (Substring "This is a test body")
    sendKeys "GoRecovered after re-editing" (Substring "Recovered after re-editing")
    sendKeys "Escape" Unconditional
    sendLine ": x" (Substring "Compose | Part")
    updatedPath <- liftIO $ singleDraftFile drafts
    liftIO $ assertEqual "backing draft path stays stable" path updatedPath
    updated <- liftIO $ B.readFile path
    assertSubstr "Recovered after re-editing" (B.unpack updated)

    step "kill the application without giving it a chance to save on exit"
    confdir <- view envConfigDir
    pid <- liftIO $ read <$> readFile (confdir </> "purebred.pid")
    liftIO $ signalProcess sigKILL pid
    sendKeys "Enter" Unconditional
    liftIO $ assertEqual "crash leaves the saved bytes intact" updated =<< B.readFile path

    step "restart and recover the indexed draft with its latest body"
    startApplication
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "Recovered after re-editing")
    sendKeys "e" (Substring "Compose | Part")
    recoveredPath <- liftIO $ singleDraftFile drafts
    liftIO $ assertEqual "resuming reuses the backing draft" path recoveredPath
    sendKeys "y" (Substring "Query")
    sent <- liftIO $ B.readFile (confdir </> "sentMail")
    assertSubstr "Recovered after re-editing" (B.unpack sent)
    liftIO $ assertEqual "successful sending removes the draft" [] =<< draftFiles drafts


testResumedDraftSurvivesFailedSend :: PurebredTestCase
testResumedDraftSurvivesFailedSend =
  purebredTmuxSession "draft lifecycle: failed send preserves a resumed draft until retry succeeds" $ \step -> do
    notmuchcfg <- view envNotmuchConfig
    path <- liftIO $ insertLifecycleDraft notmuchcfg
    original <- liftIO $ B.readFile path
    setEnvVarInSession "PUREBRED_SEND_FAIL" "1"
    startApplication
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "Recoverable lifecycle draft body")
    sendKeys "e" (Substring "Compose | Part")

    step "a failed send preserves the original backing draft"
    sendKeys "y" (Substring "PUREBRED_SEND_FAIL")
    exists <- liftIO $ doesFileExist path
    liftIO $ assertEqual "failed send retains the backing file" True exists
    liftIO $ assertEqual "failed send leaves saved content intact" original =<< B.readFile path
    maildir <- view envMaildir
    remaining <- liftIO $ draftFiles (maildir </> "Drafts")
    liftIO $ assertEqual "failed send does not duplicate the draft" [path] remaining
    count <- liftIO $ readProcessStdout_ $ proc "notmuch"
      ["--config=" <> notmuchcfg, "count", "tag:draft"]
    liftIO $ assertEqual "failed send leaves the draft indexed" "1\n" count

    step "successful retry sends the body and removes the backing file"
    sendKeys "y" (Substring "Query")
    confdir <- view envConfigDir
    sent <- liftIO $ B.readFile (confdir </> "sentMail")
    assertSubstr "Recoverable lifecycle draft body" (B.unpack sent)
    liftIO $ assertEqual "successful retry removes the backing draft" [] =<< draftFiles (maildir </> "Drafts")
    countAfter <- liftIO $ readProcessStdout_ $ proc "notmuch"
      ["--config=" <> notmuchcfg, "count", "tag:draft"]
    liftIO $ assertEqual "successful retry removes the draft from the index" "0\n" countAfter

    step "the archived copy remains indexed as sent and not draft"
    archivedPaths <- liftIO $ draftFiles (maildir </> "Sent")
    liftIO $ assertEqual "exactly one sent copy is archived" 1 (length archivedPaths)
    mapM_ (\archivedPath -> do
      assertMailSuccessfullyParsed archivedPath
      liftIO $ assertEqual "archived bytes match the submitted message" sent
        =<< B.readFile archivedPath) archivedPaths
    indexedSentPaths <- liftIO $ B.lines . LB.toStrict <$> readProcessStdout_ (proc "notmuch"
      ["--config=" <> notmuchcfg, "search", "--output=files", "tag:sent and not tag:draft"])
    liftIO $ assertEqual "the archived file is indexed with sent but without draft"
      (sort (map B.pack archivedPaths)) (sort indexedSentPaths)


testResumedDraftSurvivesFailedSave :: PurebredTestCase
testResumedDraftSurvivesFailedSave =
  purebredTmuxSession "draft lifecycle: failed save preserves the previous backing draft" $ \step -> do
    notmuchcfg <- view envNotmuchConfig
    path <- liftIO $ insertLifecycleDraft notmuchcfg
    original <- liftIO $ B.readFile path
    startApplication
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "Recoverable lifecycle draft body")
    sendKeys "e" (Substring "Compose | Part")
    maildir <- view envMaildir
    let drafts = maildir </> "Drafts"
        heldDrafts = maildir </> "held-drafts"
        heldPath = heldDrafts </> drop (length drafts + 1) path

    step "make the draft destination unwritable without deleting the previous saved copy"
    liftIO $ do
      renameDirectory drafts heldDrafts
      B.writeFile drafts "not a directory"
    sendKeys "s" (Substring "Compose: Subject")
    sendKeys "C-u" Unconditional
    sendLine "Updated lifecycle draft subject" (Substring "Compose | Part")
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "ProcessError") >>= put
    assertSubstringS "Subject: Updated lifecycle draft subject"
    exists <- liftIO $ doesFileExist heldPath
    liftIO $ assertEqual "failed save retains the previous backing file" True exists
    liftIO $ assertEqual "failed save preserves the previous saved bytes" original =<< B.readFile heldPath

    step "restore the destination and retry without leaving duplicate drafts"
    liftIO $ do
      removeFile drafts
      renameDirectory heldDrafts drafts
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    updatedPath <- liftIO $ singleDraftFile drafts
    liftIO $ assertEqual "retry keeps the backing path" path updatedPath
    saved <- liftIO $ B.readFile updatedPath
    assertSubstr "Subject: Updated lifecycle draft subject" (B.unpack saved)
    assertSubstr "Recoverable lifecycle draft body" (B.unpack saved)


testDiscardsResumedDraft :: PurebredTestCase
testDiscardsResumedDraft =
  purebredTmuxSession "draft lifecycle: explicit discard removes a resumed draft" $ \step -> do
    notmuchcfg <- view envNotmuchConfig
    _ <- liftIO $ insertLifecycleDraft notmuchcfg
    startApplication
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "Recoverable lifecycle draft body")
    sendKeys "e" (Substring "Compose | Part")

    step "explicitly discard the resumed composition"
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Tab" (Substring "Discard")
    sendKeys "Enter" (Substring "Query")
    maildir <- view envMaildir
    liftIO $ assertEqual "discard removes the saved file" [] =<< draftFiles (maildir </> "Drafts")
    count <- liftIO $ readProcessStdout_ $ proc "notmuch"
      ["--config=" <> notmuchcfg, "count", "tag:draft"]
    liftIO $ assertEqual "discard removes the indexed draft" "0\n" count
    confdir <- view envConfigDir
    sentExists <- liftIO $ doesFileExist (confdir </> "sentMail")
    liftIO $ assertEqual "discard does not send the message" False sentExists


testDraftPathDisplay :: PurebredTestCase
testDraftPathDisplay =
  purebredTmuxSession "draft lifecycle: compose displays the backing path without making it editable" $ \step -> do
    notmuchcfg <- view envNotmuchConfig
    path <- liftIO $ insertLifecycleDraft notmuchcfg
    session <- view envSessionName
    _ <- liftIO $ readProcess_ $ proc "tmux"
      ["resize-window", "-t", session, "-x", "240", "-y", "40"]
    startApplication
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "Recoverable lifecycle draft body")
    sendKeys "e" (Substring "Compose | Part") >>= put

    step "display the full path of the actual recoverable draft"
    assertSubstringS "Draft:"
    assertSubstringS (B.pack path)
    assertConditionS (Not (Substring "Compose: Draft"))

    step "normal header editing leaves the displayed path and backing file unchanged"
    sendKeys "s" (Substring "Compose: Subject")
    sendKeys "C-u" Unconditional
    sendLine "Edited subject with read-only draft path" (Substring "Compose | Part") >>= put
    assertSubstringS (B.pack path)
    maildir <- view envMaildir
    actualPath <- liftIO $ singleDraftFile (maildir </> "Drafts")
    liftIO $ assertEqual "header editing cannot change the backing path" path actualPath


testConfiguredDraftFolder :: PurebredTestCase
testConfiguredDraftFolder =
  purebredTmuxSession "draft lifecycle: configured folder stores and resumes the displayed backing file" $ \step -> do
    confdir <- view envConfigDir
    let folder = "Work in progress"
    step "configure a single draft folder name containing spaces"
    liftIO $ do
      config <- T.decodeUtf8 <$> B.readFile (confdir </> "purebred.hs")
      let marker = "        . set (confComposeView . cvSendMailCmd)"
      assertEqual "configuration insertion point" 1 (Text.count marker config)
      B.writeFile (confdir </> "purebred.hs") $ T.encodeUtf8 $
        Text.replace marker
          ("        . set (confNotmuch . nmDraftFolder) \"" <> Text.pack folder <> "\"\n" <> marker)
          config
      precompileConfig confdir
    session <- view envSessionName
    _ <- liftIO $ readProcess_ $ proc "tmux"
      ["resize-window", "-t", session, "-x", "240", "-y", "40"]
    startApplication
    composeNewMail step
    maildir <- view envMaildir
    let drafts = maildir </> folder

    step "persist the complete message in the configured folder and display its path"
    path <- liftIO $ singleDraftFile drafts
    assertMailSuccessfullyParsed path
    saved <- liftIO $ B.readFile path
    assertSubstr "This is a test body" (B.unpack saved)
    assertSubstringS "Draft:"
    assertSubstringS (B.pack path)
    liftIO $ assertEqual "the default folder has no duplicate draft" [] =<< draftFiles (maildir </> "Drafts")

    step "keep and resume without changing the backing file"
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    findMail step "tag:draft"
    sendKeys "Enter" (Substring "This is a test body")
    sendKeys "e" (Substring "Compose | Part") >>= put
    assertSubstringS (B.pack path)
    resumedPath <- liftIO $ singleDraftFile drafts
    liftIO $ assertEqual "configured folder survives resumption" path resumedPath
    sendKeys "y" (Substring "Query")
    liftIO $ assertEqual "successful send cleans the configured folder" [] =<< draftFiles drafts


insertLifecycleDraft :: FilePath -> IO FilePath
insertLifecycleDraft notmuchcfg = do
  let mail = B.unlines
        [ "From: Joe Bloggs <joe@foo.test>"
        , "To: user@to.test"
        , "Subject: Recoverable lifecycle draft"
        , "Message-ID: <draft-lifecycle@example.test>"
        , "X-Purebred-ComposeIntent: NewMail"
        , "MIME-Version: 1.0"
        , "Content-Type: text/plain; charset=us-ascii"
        , ""
        , "Recoverable lifecycle draft body"
        ]
  _ <- readProcess_ $ setStdin (byteStringInput (LB.fromStrict mail)) $
    proc "notmuch"
      ["--config=" <> notmuchcfg, "insert", "--folder", "Drafts", "--create-folder", "+draft"]
  paths <- B.lines . LB.toStrict <$> readProcessStdout_ (proc "notmuch"
    ["--config=" <> notmuchcfg, "search", "--output=files", "id:draft-lifecycle@example.test"])
  case paths of
    [path] -> pure (B.unpack path)
    _ -> assertFailure "expected exactly one indexed lifecycle draft" *> pure ""

draftFiles :: FilePath -> IO [FilePath]
draftFiles folder = concat <$> traverse filesIn ["new", "cur"]
  where
    filesIn subdir = do
      let dir = folder </> subdir
      exists <- doesDirectoryExist dir
      if exists then map (dir </>) <$> listDirectory dir else pure []

singleDraftFile :: FilePath -> IO FilePath
singleDraftFile folder = do
  paths <- draftFiles folder
  case paths of
    [path] -> pure path
    _ -> assertFailure ("expected one backing draft, found: " <> show paths) *> pure ""


testKeepDraftPreservesCompositionOnFailure :: PurebredTestCase
testKeepDraftPreservesCompositionOnFailure =
  purebredTmuxSession "failed draft save preserves composition for retry" $ \step -> do
    startApplication
    composeNewMail step
    maildir <- view envMaildir
    let drafts = maildir </> "Drafts" </> "cur"
        heldDrafts = maildir </> "Drafts" </> "held-cur"
        staging = maildir </> "Drafts" </> "tmp"
    stagingBefore <- liftIO $ sort <$> listDirectory staging

    step "block draft saving with a file in place of the draft directory"
    liftIO $ do
      renameDirectory drafts heldDrafts
      B.writeFile drafts "not a directory"

    step "attempt to keep the draft"
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "ProcessError") >>= put
    assertSubstringS "From: \"Joe Bloggs\" <joe@foo.test>"
    assertSubstringS "To: user@to.test"
    assertSubstringS "Subject: Draft mail subject"
    assertSubstringS "text/plain"
    stagingAfter <- liftIO $ sort <$> listDirectory staging
    liftIO $ assertEqual "failed save removes its staging file" stagingBefore stagingAfter

    step "restore the draft directory and retry saving"
    liftIO $ do
      removeFile drafts
      renameDirectory heldDrafts drafts
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    assertFileAmountInMaildir drafts 1
    files <- liftIO $ listDirectory drafts
    case files of
      [file] -> do
        let path = drafts </> file
        assertMailSuccessfullyParsed path
        contents <- liftIO $ B.readFile path
        mapM_ (\expected -> assertSubstr expected (B.unpack contents))
          [ "From: \"Joe Bloggs\" <joe@foo.test>"
          , "To: user@to.test"
          , "Subject: Draft mail subject"
          , "This is a test body"
          ]
      _ -> liftIO $ assertFailure "expected exactly one saved draft"


testKeepDraftPreservesInvalidAddresses :: PurebredTestCase
testKeepDraftPreservesInvalidAddresses =
  purebredTmuxSession "keeping a draft preserves invalid addresses" $ \step -> do
    let addressHeaders =
          [ "From: alice@example.test, <unfinished-from"
          , "To: alice@example.test, <unfinished-to"
          , "Cc: alice@example.test, <unfinished-cc"
          , "Bcc: alice@example.test, <unfinished-bcc"
          ]
        subject = "Subject: Unfinished address draft"
        body = "Preserve this unfinished draft body"
        original = B.unlines $ addressHeaders <>
          [ subject
          , "Message-ID: <unfinished-draft@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          ]
    notmuchcfg <- view envNotmuchConfig
    step "load an unfinished draft"
    _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
      proc "notmuch"
        [ "--config=" <> notmuchcfg, "insert", "--folder", "Drafts"
        , "--create-folder", "+draft"
        ]
    setEnvVarInSession "VISUAL" "true"
    setEnvVarInSession "EDITOR" "true"
    startApplication
    findMail step "id:unfinished-draft@example.test"
    sendKeys "Enter" (Substring body)
    sendKeys "e" (Substring "Compose | Part") >>= put
    mapM_ assertSubstringS addressHeaders
    assertSubstringS subject

    step "choose Keep despite the invalid addresses"
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    maildir <- view envMaildir
    _ <- liftIO $ singleDraftFile (maildir </> "Drafts")

    step "reopen the saved draft"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendLine "tag:draft" (Substring "1 of 1")
    sendKeys "Enter" (Substring body)
    sendKeys "e" (Substring "Compose | Part") >>= put

    step "all address text and the subject survived unchanged"
    mapM_ assertSubstringS addressHeaders
    assertSubstringS subject


testKeepDraftPreservesUnicodeAddresses :: PurebredTestCase
testKeepDraftPreservesUnicodeAddresses =
  purebredTmuxSession "keeping a draft preserves mixed ASCII and Unicode addresses" $ \step -> do
    let addresses = "alice@example.test, \"Róman\" <roman@example.test>"
        addressHeaders =
          [ T.encodeUtf8 $ field <> ": " <> addresses
          | field <- ["From", "To", "Cc", "Bcc"]
          ]
        subject = "Subject: Unicode address draft"
    setEnvVarInSession "VISUAL" "true"
    setEnvVarInSession "EDITOR" "true"
    startApplication
    sendKeys "m" (Substring "Compose: From")
    sendKeys "Enter" (Substring "Compose: To")
    sendKeys "alice@example.test\r" (Substring "Subject:")
    sendKeys "Unicode address draft\r" (Substring "text/plain")

    step "enter an ASCII mailbox followed by a Unicode-named mailbox in each field"
    mapM_ (\(field, key) -> do
      sendKeys key (Substring ("Compose: " <> field))
      sendKeys "C-u" Unconditional
      sendKeys (Text.unpack addresses <> "\r") (Substring "Compose | Part"))
      [ ("From", "f"), ("To", "t"), ("Cc", "c"), ("Bcc", "b") ]
    snapshot
    mapM_ assertSubstringS addressHeaders
    assertSubstringS subject

    step "keep the draft"
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    maildir <- view envMaildir
    _ <- liftIO $ singleDraftFile (maildir </> "Drafts")

    step "reopen the draft and retain both recipients in every field"
    sendKeys ":" (Substring "Search mail")
    sendKeys "C-u" Unconditional
    sendLine "tag:draft" (Substring "1 of 1")
    sendKeys "Enter" (Substring "Unicode address draft")
    sendKeys "e" (Substring "Compose | Part") >>= put
    mapM_ assertSubstringS addressHeaders
    assertSubstringS subject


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

    let lastLineIsStatusLine = Regex "Compose \\| Part.*[[:space:]]+$^$"
    step "append an email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "From: \"Joe Bloggs\" <joe@foo.test>, testuser@foo.test"

    step "user can change to header"
    sendKeys "t" (Regex $ "To: " <> buildAnsiRegex [] ["37"] [] <> "user@to.test")

    step "append an additional from email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "To: user@to.test, testuser@foo.test"

    step "user can add cc header"
    sendKeys "c" (Substring "Compose: Cc")

    step "enter cc: email"
    sendLine "user@cc.test" lastLineIsStatusLine
      >>= assertSubstring "Cc: user@cc.test"

    step "user can change cc header"
    sendKeys "c" (Regex $ "Cc: " <> buildAnsiRegex [] ["37"] [] <> "user@cc.test")

    step "append an additional from email"
    sendLine ", testuser@foo.test" lastLineIsStatusLine
      >>= assertSubstring "Cc: user@cc.test, testuser@foo.test"

    step "user can add bcc header"
    sendKeys "b" (Substring "Compose: Bcc")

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
    sendLine ": x" (Substring "1 of 1")

    step "send mail"
    sendKeys "y" (Substring "Query")

    let fpath = testdir </> "sentMail"
    contents <- liftIO $ B.readFile fpath
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr ("Subject: Re: " <> subject) decoded
    assertSubstr "From: \"Joe Bloggs\" <joe@foo.test>" decoded
    assertSubstr "To: frase@host.example" decoded
    assertSubstr "> This is a test mail for purebred" decoded


testReplyPreservesThreadingHeaders :: PurebredTestCase
testReplyPreservesThreadingHeaders = replyThreadingHeadersTest False

testReplyPreservesThreadingHeadersWithAttachment :: PurebredTestCase
testReplyPreservesThreadingHeadersWithAttachment = replyThreadingHeadersTest True

replyThreadingHeadersTest :: Bool -> PurebredTestCase
replyThreadingHeadersTest withAttachment =
  purebredTmuxSession title $ \step -> do
    let body = "Original body for reply threading"
        original = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Reply threading regression"
          , "Message-ID: <reply-parent@example.test>"
          , "References: <reply-root@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          ]
    notmuchcfg <- view envNotmuchConfig
    step "insert a message with an existing References chain"
    _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
      proc "notmuch"
        [ "--config=" <> notmuchcfg, "insert", "--folder", "reply-headers"
        , "--create-folder"
        ]
    startApplication
    findMail step "id:reply-parent@example.test"
    sendKeys "Enter" (Substring body)

    step "reply and return from the external editor"
    sendKeys "r" (Substring ("> " <> body))
    sendLine ": x" (Substring "Compose | Part")

    step "edit the reply body again"
    sendKeys "e" (Substring ("> " <> body))
    sendKeys "oEdited reply body" (Substring "Edited reply body")
    sendKeys "Escape" Unconditional
    sendLine ": x" (Substring "Compose | Part")

    when withAttachment $ do
      step "add a file attachment to force multipart assembly"
      confdir <- view envConfigDir
      let attachmentDir = confdir </> "attachments"
      liftIO $ do
        createDirectory attachmentDir
        B.writeFile (attachmentDir </> "threading.txt") "Reply attachment payload"
      sendKeys "a" (Substring "Path:")
      sendKeys ":" Unconditional
      sendKeys "C-u" Unconditional
      sendLine attachmentDir (Substring "threading.txt")
      sendKeys "G" (Regex (buildAnsiRegex [] [] ["43"] <> "threading.txt"))
      sendKeys "Enter" (Substring "Compose | Part") >>= put
      assertSubstringS "2 of 2"
      assertSubstringS "threading.txt"

    step "send the reply and inspect its top-level threading headers"
    sendKeys "y" (Substring "Query")
    confdir <- view envConfigDir
    sent <- liftIO $ B.readFile (confdir </> "sentMail")
    liftIO $ case parseMail sent of
      Left err -> assertFailure $ "sent reply: " <> err
      Right msg -> do
        when withAttachment $
          assertEqual "sent message is multipart/mixed" True
            (maybe False (B.isPrefixOf "multipart/mixed")
              (view (headers . at "content-type") msg))
        assertEqual "In-Reply-To identifies the parent"
          (Just "<reply-parent@example.test>")
          (B.strip <$> view (headers . at "in-reply-to") msg)
        assertEqual "References preserves the chain and appends the parent"
          (Just ["<reply-root@example.test>", "<reply-parent@example.test>"])
          (B.words <$> view (headers . at "references") msg)
  where
    title
      | withAttachment = "reply with an attachment preserves top-level threading headers"
      | otherwise = "reply preserves threading headers after editing"


testReplyMarksOriginalRepliedAfterSend :: PurebredTestCase
testReplyMarksOriginalRepliedAfterSend =
  purebredTmuxSession "reply marks original replied only after successful send" $ \step -> do
    let body = "Original body for replied tag"
        firstBody = "First message before marking and replying"
        first = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Replied tag regression"
          , "Date: Fri, 25 Dec 2026 10:00:00 +0000"
          , "Message-ID: <replied-tag-first@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , firstBody
          ]
        original = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Replied tag regression"
          , "Date: Fri, 25 Dec 2026 11:00:00 +0000"
          , "Message-ID: <replied-tag-parent@example.test>"
          , "In-Reply-To: <replied-tag-first@example.test>"
          , "References: <replied-tag-first@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          ]
    notmuchcfg <- view envNotmuchConfig
    let assertRepliedCount messageId expected = do
          count <- liftIO $ readProcessStdout_ $ proc "notmuch"
            [ "--config=" <> notmuchcfg, "count"
            , "id:" <> messageId <> " and tag:replied"
            ]
          liftIO $ assertEqual ("message's replied tag: " <> messageId) expected count
        assertOriginalRepliedCount = assertRepliedCount "replied-tag-first@example.test"
    step "insert two messages in a thread without the replied tag"
    mapM_ (\message -> liftIO $ readProcess_ $
      setStdin (byteStringInput (LB.fromStrict message)) $
        proc "notmuch"
          [ "--config=" <> notmuchcfg, "insert", "--folder", "reply-tags"
          , "--create-folder", "-replied"
          ]) [first, original]
    setEnvVarInSession "PUREBRED_SEND_FAIL" "1"
    startApplication
    findMail step "id:replied-tag-first@example.test"
    sendKeys "Enter" (Substring firstBody)

    step "marking advances selection without changing the displayed reply target"
    sendKeys "*" (Substring "Message 2 of 2") >>= put
    assertSubstringS firstBody

    step "starting a reply does not mark the original replied"
    sendKeys "r" (Substring ("> " <> firstBody))
    sendLine ": x" (Substring "Compose | Part")
    assertOriginalRepliedCount "0\n"

    step "a failed send does not mark the original replied"
    sendKeys "y" (Substring "PUREBRED_SEND_FAIL")
    assertOriginalRepliedCount "0\n"

    step "a successful retry marks the original replied"
    sendKeys "y" (Substring "Query")
    confdir <- view envConfigDir
    assertMailSuccessfullyParsed (confdir </> "sentMail")
    assertOriginalRepliedCount "1\n"
    assertRepliedCount "replied-tag-parent@example.test" "0\n"
    sent <- liftIO $ B.readFile (confdir </> "sentMail")
    liftIO $ case parseMail sent of
      Left err -> assertFailure $ "sent reply: " <> err
      Right msg -> assertEqual "reply identifies the displayed, not selected message"
        (Just "<replied-tag-first@example.test>")
        (B.strip <$> view (headers . at "in-reply-to") msg)

    step "the original thread immediately shows the replied indicator"
    snapshot
    assertConditionS (Regex
      ("\\([0-9]+\\)[[:space:]]+I?r[[:space:]]"
        <> "[^\n]*Replied tag regression"))


testReplyDraftMarksOriginalRepliedAfterSend :: PurebredTestCase
testReplyDraftMarksOriginalRepliedAfterSend =
  purebredTmuxSession "resumed reply draft marks original replied only after successful send" $ \step -> do
    let body = "Original body for resumed reply draft"
        original = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Resumed reply draft regression"
          , "Message-ID: <reply-draft-parent@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          ]
    notmuchcfg <- view envNotmuchConfig
    let assertOriginalRepliedCount expected = do
          count <- liftIO $ readProcessStdout_ $ proc "notmuch"
            [ "--config=" <> notmuchcfg, "count"
            , "id:reply-draft-parent@example.test and tag:replied"
            ]
          liftIO $ assertEqual "original message's replied tag" expected count
    step "insert the original message without the replied tag"
    _ <- liftIO $ readProcess_ $
      setStdin (byteStringInput (LB.fromStrict original)) $
        proc "notmuch"
          [ "--config=" <> notmuchcfg, "insert", "--folder", "reply-draft"
          , "--create-folder", "-replied"
          ]
    setEnvVarInSession "PUREBRED_SEND_FAIL" "1"
    startApplication
    findMail step "id:reply-draft-parent@example.test"
    sendKeys "Enter" (Substring body)

    step "reply and save the composition as a draft"
    sendKeys "r" (Substring ("> " <> body))
    sendLine ": x" (Substring "Compose | Part")
    sendKeys "q" (Substring "Keep draft?")
    sendKeys "Enter" (Substring "Draft saved")
    assertOriginalRepliedCount "0\n"

    step "find and resume the reply draft"
    sendKeys ":" (Substring "Query:")
    sendKeys "C-u" Unconditional
    sendLine "tag:draft" (Substring "1 of 1")
    sendKeys "Enter" (Substring body)
    sendKeys "e" (Substring "Compose | Part")
    assertOriginalRepliedCount "0\n"

    step "a failed send of the resumed draft does not mark the original replied"
    sendKeys "y" (Substring "PUREBRED_SEND_FAIL")
    assertOriginalRepliedCount "0\n"

    step "a successful retry preserves threading without exposing draft metadata"
    sendKeys "y" (Substring "Query")
    confdir <- view envConfigDir
    sent <- liftIO $ B.readFile (confdir </> "sentMail")
    liftIO $ case parseMail sent of
      Left err -> assertFailure $ "sent reply draft: " <> err
      Right msg -> do
        assertEqual "reply identifies the original message"
          (Just "<reply-draft-parent@example.test>")
          (B.strip <$> view (headers . at "in-reply-to") msg)
        assertEqual "draft-only composition intent is not sent"
          Nothing (view (headers . at "x-purebred-composeintent") msg)

    step "sending the resumed reply marks the original replied"
    assertOriginalRepliedCount "1\n"


testReplyTagPreservesChangesAndSupportsUndoRedo :: PurebredTestCase
testReplyTagPreservesChangesAndSupportsUndoRedo =
  purebredTmuxSession "reply tag preserves newer tags and supports undo and redo" $ \step -> do
    let body = "Original body for reply tag undo"
        original = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Reply tag undo regression"
          , "Message-ID: <reply-tag-undo@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          ]
    notmuchcfg <- view envNotmuchConfig
    let readParentTags = do
          output <- liftIO $ readProcessStdout_ $ proc "notmuch"
            [ "--config=" <> notmuchcfg, "search", "--output=tags"
            , "id:reply-tag-undo@example.test"
            ]
          pure (sort (B.lines (LB.toStrict output)))
        assertParentTags expected = do
          actual <- readParentTags
          liftIO $ assertEqual "original message's complete tag set" expected actual
    step "insert the original message without the replied tag"
    _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
      proc "notmuch"
        [ "--config=" <> notmuchcfg, "insert", "--folder", "reply-tag-undo"
        , "--create-folder", "-replied"
        ]
    startApplication
    findMail step "id:reply-tag-undo@example.test"
    sendKeys "Enter" (Substring body)

    step "prepare a reply and suspend the composition"
    sendKeys "r" (Substring ("> " <> body))
    sendLine ": x" (Substring "Compose | Part")
    sendKeys "Tab" (Substring "Query")

    step "change the original's tags while the reply is in progress"
    sendKeys "Enter" (Substring body)
    sendKeys "Up" (Substring "From: sender@example.test")
    sendKeys "`" (Substring "Tag current message")
    sendLine "+while-composing" (Not (Substring "Labels:")) >>= put
    assertSubstringS "while-composing"
    before <- readParentTags
    liftIO $ do
      assertEqual "the new tag is present before sending" True ("while-composing" `elem` before)
      assertEqual "the reply is not yet tagged" False ("replied" `elem` before)
    sendKeys "q" (Substring "Query")
    sendKeys "Tab" (Substring "Compose | Part")

    step "sending preserves the newer tags and adds replied"
    sendKeys "y" (Substring "Query")
    confdir <- view envConfigDir
    assertMailSuccessfullyParsed (confdir </> "sentMail")
    let after = sort ("replied" : before)
    assertParentTags after

    step "undo removes only replied, not the earlier manual tag change"
    sendKeys "C-u" (Substring "undo: 1 message") >>= put
    assertSubstringS "while-composing"
    assertParentTags before

    step "redo restores replied and preserves the other tags"
    sendKeys "C-r" (Substring "redo: 1 message") >>= put
    assertSubstringS "while-composing"
    assertParentTags after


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
          --   * Drafts contains a recoverable copy before sending
          --   * Sent folder doesn't exist yet
          --
          step "Drafts contains one recoverable copy before sending"
          draftPath <- liftIO $ singleDraftFile (mdir </> "Drafts")
          assertMailSuccessfullyParsed draftPath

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
          liftIO $ assertEqual "successful sending removes the backing draft" []
            =<< draftFiles (mdir </> "Drafts")

          step "Sent directory has a new entry"
          assertFileAmountInMaildir (mdir </> "Sent" </> "cur") 1


testSendRejectsInvalidAddresses :: [PurebredTestCase]
testSendRejectsInvalidAddresses =
  [ purebredTmuxSession ("sending rejects " <> label) $ \step -> do
      let subject = "Subject: Send validation draft"
          body = "Retain this body when sending is rejected"
          addresses =
            [ (name, maybe value id (lookup name overrides))
            | (name, value) <-
                [ ("From", "from@example.test"), ("To", "to@example.test")
                , ("Cc", ""), ("Bcc", "")
                ]
            ]
          addressHeaders =
            [ B.pack name <> ": " <> B.pack value
            | (name, value) <- addresses
            ]
          original = B.unlines $ addressHeaders <>
            [ subject
            , "Message-ID: <send-validation@example.test>"
            , "MIME-Version: 1.0"
            , "Content-Type: text/plain; charset=us-ascii"
            , ""
            , body
            ]
      step "open a draft with invalid send headers"
      notmuchcfg <- view envNotmuchConfig
      _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
        proc "notmuch"
          [ "--config=" <> notmuchcfg, "insert", "--folder", "Drafts"
          , "--create-folder", "+draft"
          ]
      setEnvVarInSession "VISUAL" "true"
      setEnvVarInSession "EDITOR" "true"
      startApplication
      findMail step "id:send-validation@example.test"
      sendKeys "Enter" (Substring body)
      sendKeys "e" (Substring "Compose | Part") >>= put
      mapM_ assertSubstringS addressHeaders

      step "sending rejects the headers without clearing the composition"
      sendKeys "y" (Substring warning) >>= put
      mapM_ assertSubstringS addressHeaders
      assertSubstringS subject
      assertSubstringS "text/plain"
      confdir <- view envConfigDir
      sent <- liftIO $ doesFileExist (confdir </> "sentMail")
      liftIO $ assertEqual "send command was not called" False sent
      maildir <- view envMaildir
      sentDirectory <- liftIO $ doesDirectoryExist (maildir </> "Sent")
      liftIO $ assertEqual "no sent copy was created" False sentDirectory

      step "correct the address and send the retained composition"
      sendKeys key (Substring ("Compose: " <> B.pack field))
      sendKeys "C-u" Unconditional
      sendKeys "fixed@example.test\r" (Substring "Compose | Part")
      sendKeys "y" (Substring "Query")
      contents <- liftIO $ B.readFile (confdir </> "sentMail")
      assertSubstr (field <> ": fixed@example.test") (B.unpack contents)
      assertSubstr (B.unpack subject) (B.unpack contents)
      assertSubstr (B.unpack body) (B.unpack contents)
  | (label, field, key, overrides, warning) <-
      [ ("invalid " <> field, field, key, [(field, "<unfinished-address")], "Failed reading")
      | (field, key) <- [("From", "f"), ("To", "t"), ("Cc", "c"), ("Bcc", "b")]
      ] <>
      [ ("empty From", "From", "f", [("From", "")],
          "From must contain at least one mailbox")
      , ("missing recipients", "To", "t", [("To", "")],
          "At least one recipient is required")
      , ("empty recipient groups", "To", "t",
          [("To", "To:;"), ("Cc", "Cc:;"), ("Bcc", "Bcc:;")],
          "At least one recipient is required")
      ]
  ]


testSendAllowsRecipientOnlyMessages :: [PurebredTestCase]
testSendAllowsRecipientOnlyMessages =
  [ purebredTmuxSession ("sending accepts " <> label) $ \step -> do
      setEnvVarInSession "VISUAL" "true"
      setEnvVarInSession "EDITOR" "true"
      startApplication

      step "compose without a To recipient"
      sendKeys "m" (Substring "Compose: From")
      sendKeys "Enter" (Substring "Compose: To")
      sendKeys "Enter" (Substring "Subject:")
      sendKeys "Recipient-only message\r" (Substring "Compose | Part")

      step "set the only recipient"
      sendKeys key (Substring ("Compose: " <> B.pack field))
      sendKeys (recipient <> "\r") (Substring "Compose | Part")

      step "send and verify the recipient headers"
      sendKeys "y" (Substring "Query")
      confdir <- view envConfigDir
      sent <- liftIO $ B.readFile (confdir </> "sentMail")
      let expected = B.unlines [B.pack field <> ": " <> B.pack recipient, "", "body"]
      liftIO $ case (parseMail expected, parseMail sent) of
        (Right original, Right actual) -> do
          assertEqual "To" (view (headerTo defaultCharsets) original) (view (headerTo defaultCharsets) actual)
          assertEqual "Cc" (view (headerCC defaultCharsets) original) (view (headerCC defaultCharsets) actual)
          assertEqual "Bcc" (view (headerBCC defaultCharsets) original) (view (headerBCC defaultCharsets) actual)
        result -> assertFailure ("Could not parse recipient headers: " <> show result)
      findMail step "tag:sent"
      maildir <- view envMaildir
      assertFileAmountInMaildir (maildir </> "Sent" </> "cur") 1
  | (label, field, key, recipient) <-
      [ ("Cc-only recipients", "Cc", "c", "cc@example.test")
      , ("Bcc-only recipients", "Bcc", "b", "bcc@example.test")
      , ("a nonempty recipient group", "To", "t", "Team: member@example.test;")
      ]
  ]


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
    sendLine "id:1234@url" (Substring "1 of 1")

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
          , "Date: Fri, 25 Dec 2026 10:00:00 +0000"
          , "Message-ID: <edit-as-new-utf8@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , "Edit as new with encoded headers"
          ]
        selectedDraft = B.unlines
          [ "From: sender@example.test"
          , "To: joe@foo.test"
          , "Subject: Selected draft must survive"
          , "Date: Fri, 25 Dec 2026 11:00:00 +0000"
          , "Message-ID: <edit-as-new-selected@example.test>"
          , "References: <edit-as-new-utf8@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , "Do not delete this selected draft"
          ]
    mapM_ (\message -> liftIO $ readProcess_ $
      setStdin (byteStringInput (LB.fromStrict message)) $
        proc "notmuch"
          ["--config=" <> notmuchcfg, "insert", "--folder", "Drafts", "--create-folder", "+draft"])
      [original, selectedDraft]
    startApplication
    findMail step "id:edit-as-new-utf8@example.test"

    step "open mail"
    sendKeys "Enter" (Substring "Edit as new with encoded headers")

    step "mark the displayed draft and select a different draft"
    sendKeys "*" (Substring "Message 2 of 2") >>= put
    assertSubstringS "Edit as new with encoded headers"

    step "edit as new"
    sendKeys "e" (Substring "Compose | Part") >>= put
    assertSubstringS $ T.encodeUtf8 "From: \"Róman Joost\" <from@example.test>"
    assertSubstringS $ T.encodeUtf8 "To: \"Róman Joost\" <to@example.test>"
    assertSubstringS $ T.encodeUtf8 "Cc: \"Róman Joost\" <cc@example.test>"
    assertSubstringS $ T.encodeUtf8 "Bcc: \"Róman Joost\" <bcc@example.test>"
    assertSubstringS $ T.encodeUtf8 "Subject: Résumé"

    let assertRemainingDrafts displayedCount =
          mapM_ (\(messageId, expected) -> do
            count <- liftIO $ readProcessStdout_ $ proc "notmuch"
              ["--config=" <> notmuchcfg, "count", "tag:draft and id:" <> messageId]
            liftIO $ assertEqual ("remaining draft: " <> messageId) expected count)
            [ ("edit-as-new-utf8@example.test", displayedCount)
            , ("edit-as-new-selected@example.test", "1\n")
            ]
    step "both displayed and selected drafts remain indexed while composing"
    assertRemainingDrafts "1\n"

    step "send mail"
    sendKeys "y" (Substring "Query")
    step "successful sending removes only the displayed draft from the draft index"
    assertRemainingDrafts "0\n"
    testdir <- view envConfigDir
    sent <- liftIO $ B.readFile (testdir </> "sentMail")
    liftIO $ case (parseMail original, parseMail sent) of
      (Right expected, Right actual) -> do
        assertEqual "displayed draft body"
          True (B.isInfixOf "Edit as new with encoded headers" sent)
        assertEqual "From" (view (headerFrom defaultCharsets) expected) (view (headerFrom defaultCharsets) actual)
        assertEqual "To" (view (headerTo defaultCharsets) expected) (view (headerTo defaultCharsets) actual)
        assertEqual "Cc" (view (headerCC defaultCharsets) expected) (view (headerCC defaultCharsets) actual)
        assertEqual "Bcc" (view (headerBCC defaultCharsets) expected) (view (headerBCC defaultCharsets) actual)
        assertEqual "Subject" (view (headerSubject defaultCharsets) expected)
          (Text.stripEnd <$> view (headerSubject defaultCharsets) actual)
      (Left err, _) -> assertFailure $ "original message: " <> err
      (_, Left err) -> assertFailure $ "sent message: " <> err


testInboxEditAsNew :: [PurebredTestCase]
testInboxEditAsNew =
  [ purebredTmuxSession ("inbox edit as new: " <> action <> " removes only the new draft") $ \step -> do
      notmuchcfg <- view envNotmuchConfig
      maildir <- view envMaildir
      let sourceId = "inbox-edit-as-new@example.test"
          body = "Original inbox body must survive"
          editedBody = "Separate draft body after editing"
          original = B.unlines
            [ "From: sender@example.test"
            , "To: recipient@example.test"
            , "Subject: Inbox edit-as-new lifecycle"
            , "Date: Thu, 31 Dec 2026 10:00:00 +0000"
            , "Message-ID: <" <> B.pack sourceId <> ">"
            , "MIME-Version: 1.0"
            , "Content-Type: text/plain; charset=us-ascii"
            , "Content-Disposition: inline"
            , ""
            , body
            ]
      step "insert a non-draft inbox message and record its actual file"
      _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
        proc "notmuch"
          [ "--config=" <> notmuchcfg, "insert", "--folder", "Inbox"
          , "--create-folder", "+inbox", "-draft", "-unread"
          ]
      sourcePath <- liftIO $ do
        paths <- B.lines . LB.toStrict <$> readProcessStdout_ (proc "notmuch"
          ["--config=" <> notmuchcfg, "search", "--output=files", "id:" <> sourceId])
        case paths of
          [path] -> pure (B.unpack path)
          _ -> assertFailure "expected exactly one inbox source file" *> pure ""
      sourceBytes <- liftIO $ B.readFile sourcePath
      let assertOriginalUnchanged = liftIO $ do
            assertEqual "original inbox file still exists" True =<< doesFileExist sourcePath
            assertEqual "original inbox bytes are unchanged" sourceBytes =<< B.readFile sourcePath
            paths <- B.lines . LB.toStrict <$> readProcessStdout_ (proc "notmuch"
              ["--config=" <> notmuchcfg, "search", "--output=files", "id:" <> sourceId])
            assertEqual "original inbox file remains indexed" [B.pack sourcePath] paths
            count <- readProcessStdout_ $ proc "notmuch"
              [ "--config=" <> notmuchcfg, "count"
              , "id:" <> sourceId <> " and tag:inbox and not tag:draft"
              ]
            assertEqual "original remains an inbox message, not a draft" "1\n" count
      startApplication
      findMail step ("id:" <> sourceId)
      sendKeys "Enter" (Substring body)
      sendKeys "e" (Substring "Compose | Part")
      assertOriginalUnchanged

      step "edit the copied body and automatically save a separate complete draft"
      sendKeys "e" (Substring body)
      sendKeys ("Go" <> B.unpack editedBody) (Substring editedBody)
      sendKeys "Escape" Unconditional
      sendLine ": x" (Substring "Compose | Part")
      draftPath <- liftIO $ singleDraftFile (maildir </> "Drafts")
      liftIO $ assertEqual "the draft does not reuse the inbox source path" False
        (draftPath == sourcePath)
      assertMailSuccessfullyParsed draftPath
      saved <- liftIO $ B.readFile draftPath
      assertSubstr (B.unpack editedBody) (B.unpack saved)
      indexedDrafts <- liftIO $ B.lines . LB.toStrict <$> readProcessStdout_ (proc "notmuch"
        ["--config=" <> notmuchcfg, "search", "--output=files", "tag:draft"])
      liftIO $ assertEqual "only the separate backing draft is indexed as a draft"
        [B.pack draftPath] indexedDrafts
      assertOriginalUnchanged

      if shouldSend
        then do
          step "send the copied composition"
          sendKeys "y" (Substring "Query")
          confdir <- view envConfigDir
          sent <- liftIO $ B.readFile (confdir </> "sentMail")
          assertSubstr (B.unpack editedBody) (B.unpack sent)
        else do
          step "explicitly discard the copied composition"
          sendKeys "q" (Substring "Keep draft?")
          sendKeys "Tab" (Substring "Discard")
          sendKeys "Enter" (Substring "Query")
          confdir <- view envConfigDir
          sent <- liftIO $ doesFileExist (confdir </> "sentMail")
          liftIO $ assertEqual "discard does not send the copied message" False sent

      step "the original inbox message survives and only the new draft is cleaned up"
      assertOriginalUnchanged
      liftIO $ assertEqual "the copied backing draft is removed" []
        =<< draftFiles (maildir </> "Drafts")
      draftCount <- liftIO $ readProcessStdout_ $ proc "notmuch"
        ["--config=" <> notmuchcfg, "count", "tag:draft"]
      liftIO $ assertEqual "the copied draft is no longer indexed" "0\n" draftCount
  | (action, shouldSend) <- [("sending", True), ("discarding", False)]
  ]


testEditAsNewDecodingFailureStaysInMailView :: PurebredTestCase
testEditAsNewDecodingFailureStaysInMailView =
  purebredTmuxSession "failed edit as new stays in mail view" $ \step -> do
    let body = "Original draft body survives failed attachment decoding"
        original = B.intercalate "\r\n"
          [ "From: sender@example.test"
          , "To: recipient@example.test"
          , "Subject: Draft with malformed attachment"
          , "Message-ID: <edit-as-new-error@example.test>"
          , "MIME-Version: 1.0"
          , "Content-Type: multipart/mixed; boundary=edit-as-new-error"
          , ""
          , "--edit-as-new-error"
          , "Content-Type: text/plain; charset=us-ascii"
          , ""
          , body
          , "--edit-as-new-error"
          , "Content-Type: application/octet-stream"
          , "Content-Disposition: attachment; filename=broken.bin"
          , "Content-Transfer-Encoding: base64"
          , ""
          , "%%%not-base64%%%"
          , "--edit-as-new-error--"
          , ""
          ]
    notmuchcfg <- view envNotmuchConfig
    step "insert a draft with a readable body and malformed attachment"
    _ <- liftIO $ readProcess_ $ setStdin (byteStringInput (LB.fromStrict original)) $
      proc "notmuch"
        [ "--config=" <> notmuchcfg, "insert", "--folder", "Drafts"
        , "--create-folder", "+draft"
        ]
    startApplication
    findMail step "id:edit-as-new-error@example.test"
    sendKeys "Enter" (Substring body)
    let readDraft = liftIO $ readProcessStdout_ $ proc "notmuch"
          [ "--config=" <> notmuchcfg, "show", "--format=raw"
          , "id:edit-as-new-error@example.test"
          ]
    savedDraft <- readDraft

    step "failed reconstruction reports an error without entering composition"
    sendKeys "e" (Substring "Decoding error:") >>= put
    assertSubstringS body
    assertConditionS (Not (Substring "Compose | Part"))

    step "the original draft remains indexed and readable unchanged"
    contents <- readDraft
    liftIO $ assertEqual "original draft contents" savedDraft contents

    step "mail view bindings still open the original attachments"
    sendKeys "v" (Substring "broken.bin")
    sendKeys "q" (Substring body)
    sendKeys "Escape" (Substring "1 of 1")


testGroupReply :: PurebredTestCase
testGroupReply =
  purebredTmuxSession "group reply Cc's recipients of parent" $ \step -> do
    startApplication
    step "focus search edit"
    sendKeys ":" (Regex (buildAnsiRegex [] ["37"] [] <> "tag"))

    step "delete all input"
    sendKeys "C-u" (Regex ("Query: " <> buildAnsiRegex [] ["39"] [] <> "[[:space:]]+"))

    step "search for msg <20170817035004.55C4580B8F@host.example>"
    sendLine "id:20170817035004.55C4580B8F@host.example" (Substring "1 of 1")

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
    sendLine "multipart/mixed" (Substring "1 of 1")

    step "open thread"
    sendKeys "Enter" (Substring "Hello, this is a plain text version with a different body")

    step "show attachments"
    sendKeys "v" (Substring "Attachments")

    step "reply and expect first attachment quoted in reply"
    sendKeys "r" (Substring "Hello, this is a different sentence in the main body")
