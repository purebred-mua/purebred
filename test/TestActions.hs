-- This file is part of purebred
-- Copyright (C) 2018 Róman Joost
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
import Test.Tasty.HUnit (testCase, (@?=))
import qualified Data.Vector as Vector

import Purebred.Types
import Purebred.UI.Views (swapWidget)
import Purebred.UI.Widgets (ellipsize)


tests :: TestTree
tests = testGroup "action tests" [testSwapBottom, testEllipsize]

testEllipsize :: TestTree
testEllipsize = testGroup "sender truncation"
  [ testCase "short sender" $ ellipsize 20 "Alice" @?= "Alice"
  , testCase "exact width" $ ellipsize 5 "Alice" @?= "Alice"
  , testCase "long sender" $ ellipsize 10 "longsender@example.test" @?= "longsende…"
  , testCase "no space" $ ellipsize 0 "Alice" @?= ""
  , testCase "negative width" $ ellipsize (-1) "Alice" @?= ""
  , testCase "one column" $ ellipsize 1 "Alice" @?= "…"
  , testCase "wide characters" $ ellipsize 6 "界界界界" @?= "界界…"
  , testCase "combining characters" $ ellipsize 3 "e\x0301\&cole" @?= "e\x0301\&c…"
  ]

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
