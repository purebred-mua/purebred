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

{- |

Regression tests for the lazily loaded thread list (issue #284).

libnotmuch is not thread safe, so consuming the lazy list must never
call into it from a thread other than the server thread, whatever
else is happening to the database at the time.

-}
module Regression.Storage (tests) where

import Control.Concurrent.Async (async, cancel, forConcurrently_, wait)
import Control.Concurrent (threadDelay)
import Control.Exception (evaluate)
import Control.Monad (forM_, forever, replicateM_, void)
import Control.Monad.Except (runExceptT)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity(..))
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performMajorGC)
import System.Process (CreateProcess(env), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import qualified Notmuch

import Purebred.Storage.Client
  (Server, countMessages, getThreadMessages, getThreads, messageTagModify)
import Purebred.Storage.Server (startServer)
import Purebred.Storage.Tags (TagOp(AddTag, RemoveTag))
import Purebred.Types (ThreadLoadStrategy(..))

tests :: TestTree
tests = testGroup "storage"
  [ testCase "eager list consumed while server is busy" (lazyListRace Eager)
  , testCase "requery list consumed while server is busy" (lazyListRace Requery)
  , testCase "eager list does not retain writer lock"
      (partialListLock Eager)
  , testCase "partial requery list does not retain writer lock"
      (partialListLock Requery)
  , testCase "eager keeps result stable" (newThreadVisibility Eager 700)
  , testCase "requery includes newly indexed thread"
      (newThreadVisibility Requery 701)
  ]

newThreadVisibility :: ThreadLoadStrategy -> Int -> IO ()
newThreadVisibility strategy expected =
  withSystemTempDirectory "purebred-storage-change" $ \dir -> do
    server <- setup dir
    threads <- orFail =<< runExceptT
      (getThreads strategy (\_ -> pure ()) "*" server)
    _ <- evaluate (length (take 1 (toList threads)))
    writeFile (dir </> "Maildir" </> "new" </> "msg701") (message 701)
    runNotmuch dir ["new"]
    length (toList threads) @?= expected
  where
    message :: Int -> String
    message i = unlines
      [ "From: sender@example.invalid"
      , "To: test@example.invalid"
      , "Subject: Independent thread " <> show i
      , "Message-ID: <repro-" <> show i <> "@example.invalid>"
      , "Date: Sat, 13 Dec 2025 10:00:00 +0000"
      , ""
      , "body " <> show i
      ]

partialListLock :: ThreadLoadStrategy -> IO ()
partialListLock strategy = withSystemTempDirectory "purebred-storage-lock" $ \dir -> do
  server <- setup dir
  threads <- orFail =<< runExceptT
    (getThreads strategy (\_ -> pure ()) "*" server)
  _ <- evaluate (length (take 1 (toList threads)))
  threadDelay 5000000
  performMajorGC
  let cmd = (proc "notmuch" ["tag", "+external", "*"])
        { env = Just [("NOTMUCH_CONFIG", dir </> "notmuch-config"), ("HOME", dir)] }
  result <- timeout 15000000 (readCreateProcessWithExitCode cmd "")
  _ <- evaluate (length (take 1 (toList threads)))
  case result of
    Nothing -> assertFailure "notmuch tag blocked on the database lock"
    Just (ExitSuccess, _, _) -> pure ()
    Just (ExitFailure _, out, err) ->
      assertFailure ("notmuch tag failed: " <> out <> err)

-- Enough for several chunks, so a chunk boundary is crossed often.
numThreads :: Int
numThreads = 700

-- | One consumer thread walks the whole lazy list while other threads
-- keep the server busy with reads and tag writes.  Without all
-- libnotmuch access confined to the server thread, this crashes the
-- process or fails with a Xapian error.
lazyListRace :: ThreadLoadStrategy -> IO ()
lazyListRace strategy = withSystemTempDirectory "purebred-storage" $ \dir -> do
  server <- setup dir
  Just unread <- pure (Notmuch.mkTag "unread")
  firstThreads <- orFail =<< runExceptT
    (getThreads strategy (\_ -> pure ()) "*" server)
  (firstThread:_) <- pure (toList firstThreads)
  mails <- orFail =<< runExceptT
    (getThreadMessages (Identity firstThread) server)

  replicateM_ 20 $ do
    threads <- orFail =<< runExceptT
      (getThreads strategy (\_ -> pure ()) "*" server)
    -- a mail-check poller and a tagger, as in the real application
    poller <- async . forever . void . runExceptT $ countMessages "*" server
    tagger <- async . forever . forM_ [AddTag unread, RemoveTag unread] $ \op ->
      void . runExceptT $ messageTagModify [op] (toList mails) server
    n <- async (pure $! length threads)
    len <- wait n
    cancel poller
    cancel tagger
    len @?= numThreads

  -- Many consumers at once, each forcing chunks and their ends.
  threads <- orFail =<< runExceptT
    (getThreads strategy (\_ -> pure ()) "*" server)
  forConcurrently_ [1 .. 8 :: Int] $ \_ -> length threads `seq` pure ()

orFail :: Show e => Either e a -> IO a
orFail = either (assertFailure . show) pure

-- | Create a maildir with 'numThreads' independent messages, index it
-- with the notmuch CLI and start a server on it.
setup :: FilePath -> IO Server
setup dir = do
  let maildir = dir </> "Maildir"
      config = dir </> "notmuch-config"
  createDirectoryIfMissing True (maildir </> "new")
  forM_ [1 .. numThreads] $ \i ->
    writeFile (maildir </> "new" </> ("msg" <> show i)) (message i)
  writeFile config $ unlines
    [ "[database]", "path=" <> maildir
    , "[user]", "name=Test", "primary_email=test@example.invalid"
    , "[new]", "tags=inbox;unread;"
    ]
  runNotmuch dir ["new"]
  startServer maildir >>= either (assertFailure . show) pure
  where
    message :: Int -> String
    message i = unlines
      [ "From: sender@example.invalid"
      , "To: test@example.invalid"
      , "Subject: Independent thread " <> show i
      , "Message-ID: <repro-" <> show i <> "@example.invalid>"
      , "Date: Sat, 13 Dec 2025 10:00:00 +0000"
      , ""
      , "body " <> show i
      ]

runNotmuch :: FilePath -> [String] -> IO ()
runNotmuch dir args = do
  let config = dir </> "notmuch-config"
      cmd = (proc "notmuch" args)
        { env = Just [("NOTMUCH_CONFIG", config), ("HOME", dir)] }
  (code, out, err) <- readCreateProcessWithExitCode cmd ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> assertFailure
      ("notmuch " <> unwords args <> " failed: " <> out <> err)
