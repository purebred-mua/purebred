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
import Control.Concurrent.STM
  (atomically, newEmptyTMVarIO, readTMVar)
import Control.Monad (forM_, forever, replicateM_, void)
import Control.Monad.Except (runExceptT)
import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity(..))
import Data.List (sortOn)
import Data.String (fromString)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performMajorGC)
import System.Process (CreateProcess(env), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (DependencyType(..), TestTree, dependentTestGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import qualified Notmuch

import Purebred.Storage.Client
  (Server, countMessages, getThreadMessages, getThreads, messageTagModify)
import Purebred.Storage.Server
  (Command(WithReadOnlyDatabase), ResultBox, enqueue, startServer,
   stopServerForTest)
import Purebred.Storage.Tags (TagOp(AddTag, RemoveTag))
import Purebred.Types (NotmuchThread(..), ThreadLoadStrategy(Eager, Lazy))

tests :: TestTree
tests = dependentTestGroup "storage" AllFinish
  [ testCase "server continues after a read-only command" serverReadThenWrite
  , testCase "eager thread list loads complete result" eagerThreadList
  , testCase "eager thread list sorts newest first"
      (sortedThreadList Eager Notmuch.SortNewestFirst (reverse [1 .. numThreads]))
  , testCase "eager thread list sorts oldest first"
      (sortedThreadList Eager Notmuch.SortOldestFirst [1 .. numThreads])
  , testCase "lazy thread list sorts newest first across chunks"
      (sortedThreadList Lazy Notmuch.SortNewestFirst (reverse [1 .. numThreads]))
  , testCase "lazy thread list sorts oldest first across chunks"
      (sortedThreadList Lazy Notmuch.SortOldestFirst [1 .. numThreads])
  , testCase "eager thread list sorts by message ID"
      (sortedThreadList Eager Notmuch.SortMessageId messageIdOrder)
  , testCase "lazy thread list sorts by message ID across chunks"
      (sortedThreadList Lazy Notmuch.SortMessageId messageIdOrder)
  , testCase "read-only refresh sees immediate tag changes"
      immediateTagVisibility
  , testCase "partial read-only cursor does not retain writer lock"
      partialCursorDoesNotBlockWriter
  , testCase "abandoned read-only cursor remains safe after GC"
      abandonedCursorCleansUp
  , testCase "lazy thread list consumed while the server is busy" lazyListRace
  ]

serverReadThenWrite :: IO ()
serverReadThenWrite = withSystemTempDirectory "purebred-storage-ro" $ \dir -> do
  server <- setup dir
  box <- newEmptyTMVarIO
  enqueue server $ WithReadOnlyDatabase
    (\db -> liftIO (Notmuch.databaseVersion db))
    (Just (box :: ResultBox Int))
  _ <- orFail =<< atomically (readTMVar box)
  count <- orFail =<< runExceptT (countMessages "*" server)
  count @?= numThreads

eagerThreadList :: IO ()
eagerThreadList = withSystemTempDirectory "purebred-storage-eager" $ \dir -> do
  server <- setup dir
  threads <- orFail =<< runExceptT
    (getThreads Eager Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
  length threads @?= numThreads
  stop server

sortedThreadList :: ThreadLoadStrategy -> Notmuch.Sort -> [Int] -> IO ()
sortedThreadList strategy order expected =
  withSystemTempDirectory "purebred-storage-sort" $ \dir -> do
    server <- setup dir
    threads <- orFail =<< runExceptT
      (getThreads strategy order (\_ -> pure ()) "*" server)
    map _thSubject (toList threads) @?=
      map (fromString . ("Independent thread " <>) . show) expected
    stop server

messageIdOrder :: [Int]
messageIdOrder =
  sortOn (\i -> "repro-" <> show i <> "@example.invalid") [1 .. numThreads]

immediateTagVisibility :: IO ()
immediateTagVisibility =
  withSystemTempDirectory "purebred-storage-visibility" $ \dir -> do
    server <- setup dir
    changeAndRefresh server
    retireCursors server
    stop server
  where
    changeAndRefresh server = do
      Just unread <- pure (Notmuch.mkTag "unread")
      threads <- orFail =<< runExceptT
        (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
      (firstThread:_) <- pure (toList threads)
      mails <- orFail =<< runExceptT
        (getThreadMessages (Identity firstThread) server)
      _ <- orFail =<< runExceptT
        (messageTagModify [RemoveTag unread] mails server)
      remaining <- orFail =<< runExceptT
        (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "tag:unread" server)
      length remaining @?= numThreads - 1

partialCursorDoesNotBlockWriter :: IO ()
partialCursorDoesNotBlockWriter =
  withSystemTempDirectory "purebred-storage-ro-cursor" $ \dir -> do
    server <- setup dir
    holdPartialCursor server dir
    retireCursors server
    stop server
  where
    holdPartialCursor server dir = do
      threads <- orFail =<< runExceptT
        (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
      _ <- evaluate (take 1 (toList threads))
      threadDelay 5000000

      let cmd = (proc "notmuch" ["tag", "+external", "*"])
            { env = Just
                [ ("NOTMUCH_CONFIG", dir </> "notmuch-config")
                , ("HOME", dir)
                ]
            }
      result <- timeout 15000000 (readCreateProcessWithExitCode cmd "")
      case result of
        Nothing -> assertFailure "notmuch tag blocked on the database lock"
        Just (ExitSuccess, _, _) -> pure ()
        Just (ExitFailure _, out, err) ->
          assertFailure ("notmuch tag failed: " <> out <> err)

      -- Continuing a snapshot after an external commit must not crash.
      _ <- evaluate (length threads)
      pure ()

abandonedCursorCleansUp :: IO ()
abandonedCursorCleansUp =
  withSystemTempDirectory "purebred-storage-ro-abandoned" $ \dir -> do
    server <- setup dir
    loadAndAbandon server
    retireCursors server
    count <- orFail =<< runExceptT (countMessages "*" server)
    count @?= numThreads
    stop server
  where
    loadAndAbandon server = do
      threads <- orFail =<< runExceptT
        (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
      _ <- evaluate (take 1 (toList threads))
      pure ()

retireCursors :: Server -> IO ()
retireCursors server = do
  performMajorGC
  threadDelay 1000000
  performMajorGC
  _ <- orFail =<< runExceptT (countMessages "*" server)
  threadDelay 500000

-- Enough for several chunks, so a chunk boundary is crossed often.
numThreads :: Int
numThreads = 700

-- | One consumer thread walks the whole lazy list while other threads
-- keep the server busy with reads and tag writes.  Without all
-- libnotmuch access confined to the server thread, this crashes the
-- process or fails with a Xapian error.
lazyListRace :: IO ()
lazyListRace = withSystemTempDirectory "purebred-storage" $ \dir -> do
  server <- setup dir
  Just unread <- pure (Notmuch.mkTag "unread")
  firstThreads <- orFail =<< runExceptT
    (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
  (firstThread:_) <- pure (toList firstThreads)
  mails <- orFail =<< runExceptT
    (getThreadMessages (Identity firstThread) server)

  replicateM_ 20 $ do
    threads <- orFail =<< runExceptT
      (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
    -- a mail-check poller and a tagger, as in the real application
    poller <- async . forever . void . runExceptT $ countMessages "*" server
    tagger <- async . forever . forM_ [AddTag unread, RemoveTag unread] $ \op ->
      void . runExceptT $ messageTagModify [op] (toList mails) server
    n <- async (pure $! length threads)
    len <- wait n
    cancel poller
    cancel tagger
    assertBool "stale cursor should not grow past the snapshot"
      (len >= 0 && len <= numThreads)

  -- Many consumers at once, each forcing chunks and their ends.
  threads <- orFail =<< runExceptT
    (getThreads Lazy Notmuch.SortNewestFirst (\_ -> pure ()) "*" server)
  forConcurrently_ [1 .. 8 :: Int] $ \_ -> length threads `seq` pure ()
  length threads @?= numThreads
  retireCursors server
  stop server

stop :: Server -> IO ()
stop server = stopServerForTest server >>= orFail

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
      , "Date: " <> show (1 + i `div` 60) <> " Dec 2025 10:00:"
          <> (if i `mod` 60 < 10 then "0" else "") <> show (i `mod` 60) <> " +0000"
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
