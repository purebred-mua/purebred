-- This file is part of purebred
-- Copyright (C) 2018-2026 Róman Joost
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

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module TestActions (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Brick.BChan (BChan, newBChan, readBChan, writeBChan)
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import Control.Lens (at, set, to, toListOf, view)
import Control.Monad (forM_)
import Control.Monad.Except (runExcept, runExceptT)
import Control.Concurrent (killThread)
import Data.Bifunctor (first)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LB
import System.Timeout (timeout)
import System.Directory (createDirectoryIfMissing, createDirectoryLink, getCurrentDirectory)
import System.FilePath.Posix ((</>), takeFileName)
import System.IO.Temp (withTempDirectory)
import qualified Data.Vector as Vector
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.MIME
  ( buildMessage, createTextPlainMessage, defaultCharsets, entities, headers
  , message, mime, parse
  )

import Purebred.Types
import Purebred.Types.Error (Error(..))
import Purebred.Storage.Mail (entityToBytes)
import Purebred.UI.Actions (isDraftPath, listLengthNotifier, newComposeFromMail)
import Purebred.UI.Views (swapWidget)
import Purebred.UI.Widgets (editEditorL)
import Purebred.UI.About (authors, aboutContributors)
import Purebred.Version (releaseContributors)


tests :: TestTree
tests = testGroup "action tests"
  [ testSwapBottom
  , testCase "About credits distinguish authors from release contributors" $ do
      authors @?= ["Fraser Tweedale", "Róman Joost"]
      assertBool "authors must not be repeated in the contributor list"
        (all (`notElem` authors) aboutContributors)
      aboutContributors @?= filter (`notElem` authors) releaseContributors
  , testDraftAddressLoading
  , testDraftAttachmentDecoding
  , testDraftPath
  , testCase "list length notifier coalesces while channel is full" $ do
      chan <- newBChan 1
      let generation = nextGeneration firstGeneration
      writeBChan chan (NotifyNumThreads (AtLeast 0) generation)
      (notify, _) <- listLengthNotifier chan generation
      completed <- timeout 1000000 $ do
        forM_ [1 .. 1000] $ notify . AtLeast
        notify (Exact 1000)
      case completed of
        Nothing -> assertFailure "progress notifications blocked"
        Just () -> pure ()
      _ <- readBChan chan
      final <- timeout 1000000 $ waitForExact chan
      final @?= Just (Exact 1000)
  , testCase "list length notifier can be abandoned" $ do
      chan <- newBChan 1
      generation <- pure firstGeneration
      writeBChan chan (NotifyNumThreads (AtLeast 0) generation)
      (notify, notifier) <- listLengthNotifier chan generation
      notify (Exact 10)
      killThread notifier
      _ <- readBChan chan
      noEvent <- timeout 100000 $ readBChan chan
      case noEvent of
        Nothing -> pure ()
        Just _ -> assertFailure "cancelled notifier sent an event"
  ]

testDraftPath :: TestTree
testDraftPath = testCase "draft paths resolve relative and symlinked directories" $ do
  cwd <- getCurrentDirectory
  withTempDirectory cwd "draft-path-test" $ \root -> do
    let drafts = root </> "Maildir" </> "Drafts"
        relativeDrafts = takeFileName root </> "Maildir" </> "Drafts"
        linkedDrafts = root </> "linked-drafts"
        outside = root </> "Archive" </> "Drafts" </> "cur"
        check expected folder path = do
          result <- runExceptT (isDraftPath folder path)
          case result of
            Left err -> assertFailure $ "checking draft path: " <> show err
            Right actual -> actual @?= expected
    mapM_ (createDirectoryIfMissing True) [drafts </> "cur", drafts </> "new", outside]
    createDirectoryLink drafts linkedDrafts
    check True relativeDrafts (drafts </> "cur" </> "message")
    check True relativeDrafts (drafts </> "new" </> "message")
    check True linkedDrafts (drafts </> "cur" </> "message")
    check True drafts (linkedDrafts </> "new" </> "message")
    check False relativeDrafts (outside </> "message")

testDraftAttachmentDecoding :: TestTree
testDraftAttachmentDecoding = testGroup "draft attachment decoding"
  [ testCase "base64 round-trip preserves binary bytes" $
      recompose "base64" "SGVsbG8A/w==" @?= Right ["Hello\NUL\255"]
  , testCase "quoted-printable round-trip preserves binary bytes" $
      recompose "quoted-printable" "Hello=00=FF=3D" @?= Right ["Hello\NUL\255="]
  , testCase "malformed base64 prevents composition reconstruction" $
      case parse (message mime) (attachmentMessage "base64" "%%%not-base64%%%") of
        Left err -> assertFailure $ "invalid MIME fixture: " <> err
        Right mail -> case newComposeFromMail NewMail defaultCharsets (Just mail) of
          Left (ParseError _) -> pure ()
          Left err -> assertFailure $ "expected a decoding error, got: " <> show err
          Right _ -> assertFailure "malformed attachment was accepted"
  ]
  where
    attachmentMessage encoding encoded = B.concat
      [ "Content-Type: application/octet-stream\r\n"
      , "Content-Disposition: attachment; filename=test.bin\r\n"
      , "Content-Transfer-Encoding: ", encoding, "\r\n\r\n", encoded
      ]
    recompose encoding encoded = do
      original <- first ParseError $
        parse (message mime) (attachmentMessage encoding encoded)
      compose <- newComposeFromMail NewMail defaultCharsets (Just original)
      concat <$> traverse decodeRebuilt
        (Vector.toList $ view (cAttachments . L.listElementsL) compose)
    decodeRebuilt attachment = do
      let wire = LB.toStrict $ Builder.toLazyByteString $ buildMessage attachment
      rebuilt <- first ParseError $ parse (message mime) wire
      traverse (runExcept . entityToBytes) (toListOf entities rebuilt)

testDraftAddressLoading :: TestTree
testDraftAddressLoading = testGroup "draft address loading"
  [ testGroup name
      [ testCase "preserves unfinished input after a valid mailbox" $ do
          let raw = "alice@example.test, <unfinished"
          loadAddress raw @?= Right [Text.decodeUtf8 raw]
      , testCase "preserves wholly invalid input" $ do
          let raw = "<unfinished"
          loadAddress raw @?= Right [Text.decodeUtf8 raw]
      , testCase "normalizes valid addresses without losing display names or mailboxes" $
          loadAddress "Alice   <alice@example.test>,   Bob <bob@example.test>"
            @?= Right ["\"Alice\" <alice@example.test>, \"Bob\" <bob@example.test>"]
      , testCase "still decodes valid encoded display names" $ do
          let actual = Text.concat <$>
                loadAddress "=?utf-8?Q?R=C3=B3man?= <alice@example.test>"
          (Text.isInfixOf "R\x00f3man") <$> actual @?= Right True
          Text.isInfixOf "alice@example.test" <$> actual @?= Right True
          Text.isInfixOf "=?utf-8?" <$> actual @?= Right False
      , testCase "decodes a second recipient without dropping either mailbox" $
          loadAddress "alice@example.test, =?utf-8?B?UsOzbWFu?= <roman@example.test>"
            @?= Right ["alice@example.test, \"R\x00f3man\" <roman@example.test>"]
      , testCase "quotes a decoded display-name comma so it is not a recipient separator" $
          loadAddress "=?utf-8?Q?Doe=2C_R=C3=B3man?= <roman@example.test>"
            @?= Right ["\"Doe, R\x00f3man\" <roman@example.test>"]
      ]
  | (name, header, field) <-
      [ ("From", "from", cFrom), ("To", "to", cTo)
      , ("Cc", "cc", cCc), ("Bcc", "bcc", cBcc)
      ]
  , let loadAddress raw =
          view (field . editEditorL . to E.getEditContents) <$>
            (newComposeFromMail NewMail defaultCharsets $
              Just $ set (headers . at header) (Just raw) (createTextPlainMessage ""))
  ]

waitForExact :: BChan PurebredEvent -> IO ListLength
waitForExact chan = readBChan chan >>= \event -> case event of
  NotifyNumThreads exact@(Exact _) _ -> pure exact
  _ -> waitForExact chan

testSwapBottom :: TestTree
testSwapBottom = testCase "swaps last visible widget" $ swapWidget ListOfThreads ManageThreadTagsEditor tiles @?= expected
  where
    tiles =
        Layer $ Vector.fromList
          [ Tile Visible ListOfThreads
          , Tile Visible StatusBar
          , Tile Visible SearchThreadsEditor
          , Tile Hidden ManageThreadTagsEditor
          , Tile Hidden ComposeFrom
          ]
    expected =
        Layer $ Vector.fromList
          [ Tile Visible ListOfThreads
          , Tile Visible StatusBar
          , Tile Hidden SearchThreadsEditor
          , Tile Visible ManageThreadTagsEditor
          , Tile Hidden ComposeFrom
          ]
