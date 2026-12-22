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
import Control.Lens (at, set, to, view)
import Control.Monad (forM_)
import Control.Concurrent (killThread)
import System.Timeout (timeout)
import qualified Data.Vector as Vector
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.MIME (createTextPlainMessage, defaultCharsets, headers)

import Purebred.Types
import Purebred.UI.Actions (listLengthNotifier, newComposeFromMail)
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

testDraftAddressLoading :: TestTree
testDraftAddressLoading = testGroup "draft address loading"
  [ testGroup name
      [ testCase "preserves unfinished input after a valid mailbox" $ do
          let raw = "alice@example.test, <unfinished"
          loadAddress raw @?= [Text.decodeUtf8 raw]
      , testCase "preserves wholly invalid input" $ do
          let raw = "<unfinished"
          loadAddress raw @?= [Text.decodeUtf8 raw]
      , testCase "normalizes valid addresses without losing display names or mailboxes" $
          loadAddress "Alice   <alice@example.test>,   Bob <bob@example.test>"
            @?= ["\"Alice\" <alice@example.test>, \"Bob\" <bob@example.test>"]
      , testCase "still decodes valid encoded display names" $ do
          let actual = Text.concat $
                loadAddress "=?utf-8?Q?R=C3=B3man?= <alice@example.test>"
          Text.isInfixOf "R\x00f3man" actual @?= True
          Text.isInfixOf "alice@example.test" actual @?= True
          Text.isInfixOf "=?utf-8?" actual @?= False
      , testCase "decodes a second recipient without dropping either mailbox" $
          loadAddress "alice@example.test, =?utf-8?B?UsOzbWFu?= <roman@example.test>"
            @?= ["alice@example.test, \"R\x00f3man\" <roman@example.test>"]
      , testCase "quotes a decoded display-name comma so it is not a recipient separator" $
          loadAddress "=?utf-8?Q?Doe=2C_R=C3=B3man?= <roman@example.test>"
            @?= ["\"Doe, R\x00f3man\" <roman@example.test>"]
      ]
  | (name, header, field) <-
      [ ("From", "from", cFrom), ("To", "to", cTo)
      , ("Cc", "cc", cCc), ("Bcc", "bcc", cBcc)
      ]
  , let loadAddress raw =
          view (field . editEditorL . to E.getEditContents) $
            newComposeFromMail defaultCharsets $
              Just $ set (headers . at header) (Just raw) (createTextPlainMessage "")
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
