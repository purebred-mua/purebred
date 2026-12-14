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
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Brick.BChan (BChan, newBChan, readBChan, writeBChan)
import Control.Monad (forM_)
import Control.Concurrent (killThread)
import System.Timeout (timeout)
import qualified Data.Vector as Vector

import Purebred.Types
import Purebred.UI.Actions (listLengthNotifier)
import Purebred.UI.Views (swapWidget)


tests :: TestTree
tests = testGroup "action tests"
  [ testSwapBottom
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
