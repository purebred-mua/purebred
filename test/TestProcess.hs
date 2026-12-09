-- This file is part of purebred
-- Copyright (C) 2026 Purebred contributors
--
-- purebred is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- purebred is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <http://www.gnu.org/licenses/>.

{-# LANGUAGE OverloadedStrings #-}

module TestProcess (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, poll, withAsync)
import Control.Lens (set)
import Control.Monad.Except (runExceptT)
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import qualified Data.ByteString.Char8 as B
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Purebred.System.Process

tests :: TestTree
tests = testGroup "attachment processes"
  [ testCase "captures errors without giving the viewer terminal input" $ do
      result <- runExceptT $ tryReadProcessStderrManaged $
        proc "sh" ["-c", "read line && exit 99; echo viewer-error >&2; exit 7"]
      case result of
        Right (code, err) -> do
          code @?= ExitFailure 7
          outputToText err @?= "viewer-error\n"
        Left err -> assertFailure (show err)
  , testCase "reports a missing viewer" $ do
      result <- runExceptT $ tryReadProcessStderrManaged $
        proc "/nonexistent/purebred-attachment-viewer" []
      assertBool "expected a process error" (isLeft result)
  , testCase "cancellation kills children and cleans up the attachment" $
      testCancellation "wait"
  , testCase "cancellation kills a viewer after its launcher exits" $
      testCancellation "exit 0"
  ]

testCancellation :: String -> IO ()
testCancellation afterLaunch =
  withSystemTempDirectory "purebred-viewer-test" $ \dir -> do
    let ready = dir <> "/ready"
        survived = dir <> "/survived"
        release = dir <> "/release"
        script = "trap '' TERM; "
          <> "(while [ ! -e \"$4\" ] && [ -d \"$5\" ]; do sleep 0.05; done; "
          <> "echo survived > \"$1\") & "
          <> "echo \"$2\" > \"$3\"; " <> afterLaunch
        command = set ccRunProcess tryReadProcessStderrManaged $
          EntityCommand handleExitCodeThrow (tmpfileResource DiscardTempfile)
            (\_ fp -> proc "sh" ["-c", script, "viewer", survived, fp, ready, release, dir])
            tryReadProcessStderr "attachment"
    withAsync (runExceptT $ runEntityCommand command) $ \worker -> do
      started <- timeout 2000000 (waitForFile ready)
      started @?= Just ()
      fp <- filter (/= '\n') . B.unpack <$> B.readFile ready
      threadDelay 100000
      poll worker >>= assertBool "viewer still holds stderr open" . isNothing
      stopped <- timeout 2000000 (cancel worker)
      stopped @?= Just ()
      doesFileExist fp >>= (@?= False)
      writeFile release ""
      threadDelay 700000
      doesFileExist survived >>= (@?= False)

waitForFile :: FilePath -> IO ()
waitForFile fp = do
  exists <- doesFileExist fp
  if exists then pure () else threadDelay 10000 *> waitForFile fp
