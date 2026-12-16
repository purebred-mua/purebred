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

module UAT.Attachments
  ( testAttachmentViewerExits
  , testForwardsMailSuccessfully
  , testMailcapViewerCanBeClosed
  , testOpenCommandDoesNotKillPurebred
  , testOpenEntitiesSuccessfully
  , testPipeEntitiesSuccessfully
  , testSavesEntitySuccessfully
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




testForwardsMailSuccessfully :: PurebredTestCase
testForwardsMailSuccessfully = purebredTmuxSession "forwards mail successfully" $
  \step -> do
    startApplication

    let subject = "[frase@host.example: Testmail with whitespace in the subject]"

    step "view mail"
    sendKeys "Enter" (Substring "This is a test mail")

    step "Start forwarding composition"
    sendKeys "f" (Regex $ "To: " <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+$")

    step "enter receipient address"
    sendLine "to_user@foo.test" (Substring "~")

    step "enter mail body"
    sendKeys "iFind attached a forwarded mail" (Substring "mail")

    step "exit insert mode in vim"
    sendKeys "Escape" (Substring "mail")

    step "exit vim"
    sendKeys ": x\r" (Substring "Attachments")

    step "start editing cc"
    sendKeys "c" (Substring "Cc")

    step "add cc email"
    sendKeys "cc_user@foo.test\r" (Substring "Cc: cc_user@foo.test")

    step "start editing bcc"
    sendKeys "b" (Regex $ "Bcc: " <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+$")

    step "add bcc email"
    sendKeys "bcc_user@foo.test\r" (Substring "Bcc: bcc_user@foo.test") >>= put

    assertRegexS "From: \"Joe Bloggs\" <joe@foo.test>[[:space:]]+$"
    assertSubstringS "To: to_user@foo.test"
    assertSubstringS "Cc: cc_user@foo.test"
    assertSubstringS "Bcc: bcc_user@foo.test"
    assertSubstringS ("Subject: " <> subject)
    assertSubstringS "text/plain"
    assertSubstringS "message/rfc822"

    step "send mail"
    sendKeys "y" (Substring "Query")

    testdir <- view envConfigDir
    let fpath = testdir </> "sentMail"

    assertMailSuccessfullyParsed fpath

    contents <- liftIO $ B.readFile fpath
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr subject decoded
    assertSubstr "To: to_user@foo.test" decoded
    assertSubstr "Bcc: bcc_user@foo.test" decoded
    assertSubstr "Cc: cc_user@foo.test" decoded
    assertSubstr "This is a test mail" decoded
    assertSubstr "Find attached a forwarded mail" decoded


testSavesEntitySuccessfully :: PurebredTestCase
testSavesEntitySuccessfully = purebredTmuxSession "saves entity to disk successfully" $
  \step -> do
    startApplication

    let mailbody = "This is a test mail for purebred"
        bogusSavePath = "/tmp/this/path/should/not/exist"

    -- Better check and abort the test if our made up path really does
    -- exist however unlikely we think it is.
    liftIO $ assertBool "expected bogus path to not exist" <$> doesPathExist bogusSavePath

    tmpfile <- liftIO $ emptySystemTempFile "purebred_saves_entity_to_disk_successfully"

    step "show current mail body"
    sendKeys "Enter" (Substring mailbody)

    step "list attachments"
    sendKeys "v" (Substring "text/plain; charset=utf-8")

    step "show save to disk editor"
    sendKeys "s" (Substring "Save to file")

    step "enter (wrong) path"
    sendLine bogusSavePath (Regex "(open|with)BinaryFile: does not exist")

    step "show save to disk editor (again)"
    sendKeys "s" (Regex $ "Save to file:[[:space:]]+" <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+")

    step "enter (correct) path"
    sendLine tmpfile (Substring "Attachment saved")

    snapshot
    assertConditionS (Not (Substring "Save to file"))

    contents <- liftIO $ B.readFile tmpfile
    let decoded = chr . fromEnum <$> B.unpack contents
    assertSubstr mailbody decoded



testPipeEntitiesSuccessfully :: PurebredTestCase
testPipeEntitiesSuccessfully = purebredTmuxSession "pipe entities successfully" $
  \step -> do
    setEnvVarInSession "LESS" ""
    startApplication

    step "open thread"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "show entities"
    sendKeys "v" (Substring "text/plain")

    step "pipe to"
    sendKeys "|" (Substring "Pipe to")

    step "use less"
    sendLine "less" (Regex "This is a test mail for purebred(.|[[:space:]])*\\(END\\)")


testOpenEntitiesSuccessfully :: PurebredTestCase
testOpenEntitiesSuccessfully = purebredTmuxSession "open entities successfully" $
  \step -> do
    viewer <- setUpAttachmentViewer "trap '' TERM\nsleep 30"
    startApplication

    step "open thread"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "show entities"
    sendKeys "v" (Substring "text/plain")

    step "open one entity"
    sendKeys "o" (Substring "Open With")
    sendLine viewer (Substring "Close viewer")

    step "unbound keys are consumed by the dialog"
    sendKeys "qqjj" (Substring "Close viewer")

    step "close viewer and return to attachment list"
    sendKeys "Escape" (Not (Substring "Attachment viewer"))

    step "mailer remains usable"
    sendKeys "q" (Substring "This is a test mail for purebred")
    sendKeys "v" (Substring "text/plain")

    step "resume and open the command editor again"
    sendKeys "o" (Substring "Open With")
    sendKeys "C-u" Unconditional
    sendLine viewer (Substring "Close viewer")
    sendKeys "Escape" (Not (Substring "Attachment viewer"))


testAttachmentViewerExits :: PurebredTestCase
testAttachmentViewerExits = purebredTmuxSession "attachment viewer exits automatically" $
  \step -> do
    confdir <- asks (view envConfigDir)
    let finished = confdir <> "/finished"
    viewer <- setUpAttachmentViewer $
      "while [ ! -e \"" <> finished <> "\" ]; do sleep 0.05; done"
    startApplication
    sendKeys "Enter" (Substring "This is a test mail for purebred")
    sendKeys "v" (Substring "text/plain")
    sendKeys "o" (Substring "Open With")
    sendLine viewer (Substring "Close viewer")

    step "viewer exits without user cancelling"
    liftIO $ writeFile finished ""
    waitForCondition (Not (Substring "Attachment viewer")) defaultRetries defaultBackoff

    step "focus returns to attachment list"
    sendKeys "q" (Substring "This is a test mail for purebred")
    sendKeys "v" (Substring "text/plain")


testMailcapViewerCanBeClosed :: PurebredTestCase
testMailcapViewerCanBeClosed = purebredTmuxSession "mailcap attachment viewer can be closed" $
  \step -> do
    confdir <- asks (view envConfigDir)
    viewer <- setUpAttachmentViewer "trap '' TERM\nsleep 30"
    liftIO $ copyFile viewer (confdir <> "/xdg-open")
    liftIO $ setFileMode (confdir <> "/xdg-open") 0o700
    path <- liftIO $ Env.getEnv "PATH"
    setEnvVarInSession "PATH" (confdir <> ":" <> path)
    startApplication
    sendKeys "Enter" (Substring "This is a test mail for purebred")
    sendKeys "v" (Substring "text/plain")

    step "open configured mailcap viewer"
    sendKeys "Enter" (Substring "Close viewer")

    step "close viewer with the dialog button"
    sendKeys "Enter" (Not (Substring "Attachment viewer"))



setUpAttachmentViewer :: (MonadReader Env m, MonadIO m) => String -> m FilePath
setUpAttachmentViewer script = do
  confdir <- asks (view envConfigDir)
  let viewer = confdir <> "/viewer"
  liftIO $ do
    sh <- findExecutable "sh" >>= maybe (die "missing program: sh") pure
    writeFile viewer ("#!" <> sh <> "\n" <> script <> "\n")
    setFileMode viewer 0o700
  pure viewer


testOpenCommandDoesNotKillPurebred :: PurebredTestCase
testOpenCommandDoesNotKillPurebred = purebredTmuxSession "open attachment does not kill purebred" $
  \step -> do
    startApplication

    step "open thread"
    sendKeys "Enter" (Substring "This is a test mail for purebred")

    step "show entities"
    sendKeys "v" (Substring "text/plain")

    step "open with"
    sendKeys "o" (Substring "Open With")

    step "Open with bogus command"
    sendLine "asdfasdfasdf" (Substring "ProcessError")

    step "the editor resumes after a failed command"
    sendKeys "o" (Substring "Open With")
    sendKeys "C-u" Unconditional
    sendKeys "anotherNonexistentCommand" (Substring "anotherNonexistentCommand")
    sendKeys "Escape" (Substring "text/plain")

