-- This file is part of purebred
-- Copyright (C) 2022 Fraser Tweedale and Róman Joost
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

module Purebred.Storage.Client
  (
    -- * API
    -- ** Threads
    getThreads
  , getThreadMessages
  , getThreadsByIds
  , threadTagModify
  , countMessages

    -- ** Messages
  , messageTagModify
  , messageTagRestore
  , mailFilepath
  , indexFilePath
  , unindexFilePath

  -- * Re-exports
  , Server
  ) where

import Control.Concurrent (ThreadId, forkIO)
import Control.Exception (evaluate)
import Control.Concurrent.STM (atomically , newEmptyTMVarIO, readTMVar)
import Control.Lens (firstOf, folded, view)
import Control.Monad ((<=<), void, when)
import Control.Monad.Except (ExceptT, MonadError, liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Foldable (toList)
import Data.Function (on)
import Data.Functor.Compose (Compose(..))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Traversable (for)
import qualified System.Directory
import System.IO.Unsafe (unsafeInterleaveIO)

import qualified Data.Vector as V
import qualified Notmuch

import Purebred.Storage.Server
import Purebred.Storage.Tags (TagOp, tagItem, tags)
import Purebred.System (tryIO)
import Purebred.Types
  ( ListLength(..), NotmuchThread(..), NotmuchMail(..), MailTagSnapshot(..)
  , ThreadLoadStrategy(..), decodeLenient, mailId, thId
  )
import Purebred.Types.Error (Error(MessageNotFound, ThreadNotFound))
import Purebred.Types.Items (Items, fromList)

---
--- Interacting with server
---

type Call params result =
  forall m. (MonadIO m, MonadError Error m)
  => params -> Server -> m result

type Call2 param1 param2 result =
  forall m. (MonadIO m, MonadError Error m)
  => param1 -> param2 -> Server -> m result

-- | Send command and await result
runCommand
  :: (MonadError Error m, MonadIO m)
  => (Notmuch.Database Notmuch.RW -> ExceptT Error IO a) -> Server -> m a
runCommand core server = do
  result <- liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ Command core (Just box)
    atomically $ readTMVar box
  liftEither result

-- | Enqueue command and return immediately, discarding result
_sendCommand
  :: (MonadIO m)
  => (Notmuch.Database Notmuch.RW -> ExceptT Error IO a) -> Server -> m ()
_sendCommand core server = void . liftIO . enqueue server $ Command core Nothing

-- | Enqueue command and fork an unbound thread to handle the result.
-- Returns 'ThreadId' of the result handler thread.
_runCommandWithHandler
  :: (MonadIO m)
  => (Notmuch.Database Notmuch.RW -> ExceptT Error IO a)
  -> (Either Error a -> IO ())
  -> Server -> m ThreadId
_runCommandWithHandler core handler server =
  liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ Command core (Just box)
    forkIO $ do
      r <- atomically $ readTMVar box
      handler r

---
--- Database actions
---

-- | Apply tag operations on all given mails and write the resulting
-- tags to the database
messageTagModify
  :: (Traversable t)
  => Call2 [TagOp] (t NotmuchMail) (t NotmuchMail)
messageTagModify ops msgs = runCommand $ \db ->
  for msgs $ \m -> do
    let m' = tagItem ops m
    when (((/=) `on` (S.fromList . view tags)) m m') $
      getMessage db (view mailId m')
      >>= Notmuch.messageSetTags (view tags m')
    pure m'

-- | Restore saved tags without comparing against the snapshot itself.
messageTagRestore :: (Traversable t) => Call (t MailTagSnapshot) (t MailTagSnapshot)
messageTagRestore msgs = runCommand $ \db ->
  for msgs $ \m -> do
    getMessage db (snapshotMailId m) >>= Notmuch.messageSetTags (snapshotTags m)
    pure m

-- | Returns the absolute path to the email. Typically used by the
-- email parser.
--
mailFilepath :: Call NotmuchMail FilePath
mailFilepath m = runCommand $ \db ->
  getMessage db (view mailId m) >>= Notmuch.messageFilename

-- | Return the number of messages for the given free-form search term
countMessages :: Call T.Text Int
countMessages expr = runCommand $ \db ->
  Notmuch.query db (Notmuch.Bare $ T.unpack expr)
  >>= Notmuch.queryCountMessages

-- | Creates a vector of threads from a free-form search term
--
-- The result is lazy, but libnotmuch/Xapian/talloc are not thread
-- safe, so the libnotmuch calls that produce each chunk run on the
-- server.  Requery fetches each chunk from a fresh result and
-- de-duplicates thread IDs already seen.  Eager materializes the
-- complete result before returning.
getThreads
  :: ThreadLoadStrategy
  -> (ListLength -> IO ())
  -> Call T.Text (Items NotmuchThread)
getThreads strategy notify expr server = do
  case strategy of
    Eager -> do
      threads <- runCommand (\db -> do
        ts <- Notmuch.query db (Notmuch.Bare $ T.unpack expr) >>= Notmuch.threads
        xs <- traverse (liftIO . threadToThread) ts
        liftIO $ notify (Exact (length xs))
        pure $ fromList (length xs + 1) xs) server
      pure threads
    Requery -> do
      cursor <- liftIO $
        RequeryCursor expr <$> newIORef 0 <*> newIORef S.empty
      liftIO . fmap (fromList chunkSize) $ lazyChunks notify server cursor 0

chunkSize :: Int
chunkSize = 128

data Cursor
  = RequeryCursor T.Text (IORef Int) (IORef (S.Set Notmuch.ThreadId))

-- | Runs on the server thread.  Advances the cursor.  The flag is
-- set when the cursor has no more threads.
nextChunk
  :: Cursor -> Notmuch.Database Notmuch.RW
  -> ExceptT Error IO ([NotmuchThread], Bool)
nextChunk (RequeryCursor expr offsetRef seenRef) db = do
  offset <- liftIO $ readIORef offsetRef
  seen <- liftIO $ readIORef seenRef
  ts <- Notmuch.query db (Notmuch.Bare $ T.unpack expr) >>= Notmuch.threads
  (xs, seen', consumed, done) <- collectChunk (drop offset ts) seen 0 0 []
  liftIO $ writeIORef offsetRef (offset + consumed)
  liftIO $ writeIORef seenRef seen'
  pure (xs, done)
  where
    collectChunk [] seen consumed _count xs =
      pure (reverse xs, seen, consumed, True)
    collectChunk threads seen consumed count xs
      | count == chunkSize = pure (reverse xs, seen, consumed, False)
      | otherwise = do
          let thread : rest = threads
          tid <- liftIO $ Notmuch.threadId thread
          if S.member tid seen
            then collectChunk rest seen (consumed + 1) count xs
            else do
              x <- liftIO $ threadToThread thread
              collectChunk rest (S.insert tid seen) (consumed + 1)
                (count + 1) (x : xs)

-- | Lazily read the cursor chunk by chunk, reporting the number of
-- threads loaded so far.  The reported length is exact once the
-- cursor is exhausted.  On error the list ends and the length stays
-- a lower bound.
lazyChunks
  :: (ListLength -> IO ()) -> Server -> Cursor -> Int
  -> IO [NotmuchThread]
lazyChunks notify server cursor n = unsafeInterleaveIO $
  runExceptT (runCommand (nextChunk cursor) server) >>= \r -> case r of
    Right (xs, done)
      | done -> notify (Exact (n + length xs)) *> pure xs
      | otherwise -> do
          let n' = n + length xs
          notify (AtLeast n')
          (xs ++) <$> lazyChunks notify server cursor n'
    Left _ -> notify (AtLeast n) *> pure []

threadToThread :: Notmuch.Thread a -> IO NotmuchThread
threadToThread m = do
    tgs <- Notmuch.tags m
    auth <- Notmuch.threadAuthors m
    NotmuchThread
        <$> (fixupWhitespace . decodeLenient <$> Notmuch.threadSubject m)
        <*> pure (view Notmuch.matchedAuthors auth)
        <*> Notmuch.threadNewestDate m
        <*> pure tgs
        <*> Notmuch.threadTotalMessages m
        <*> Notmuch.threadId m

-- | Returns a vector of threads that match the Thread Id's
--
getThreadsByIds :: (Traversable t) => Call (t Notmuch.ThreadId) (V.Vector NotmuchThread)
getThreadsByIds tids = runCommand $ \db -> do
  threads <- traverse (liftIO . threadToThread <=< getThread db) tids
  pure . V.fromList . toList $ threads

-- | Returns a vector of *all* messages belonging to a collection of threads
--
getThreadMessages :: (Traversable t) => Call (t NotmuchThread) (V.Vector NotmuchMail)
getThreadMessages threads server = do
  tids <- threadIds threads
  flip runCommand server $ \db -> do
    msgs <- Compose  -- 'collapse' nested 't ([] a)'
            <$> traverse (Notmuch.messages <=< getThread db) tids
    mails <- traverse (liftIO . messageToMail) msgs
    pure . V.fromList . toList $ mails

-- | Get the thread IDs /before/ entering the server thread.  A
-- 'NotmuchThread' may be an unevaluated thunk of a lazily-loaded
-- result chunk.  Forcing it inside a server command would send
-- a command to the server from the server thread, which would
-- then wait on itself forever.
threadIds :: (MonadIO m, Traversable t) => t NotmuchThread -> m (t Notmuch.ThreadId)
threadIds = liftIO . traverse (evaluate . view thId)

-- | Tag every message in the threads using its existing handle, returning
-- the before and after snapshots.
threadTagModify
  :: (Traversable t)
  => Call2 [TagOp] (t NotmuchThread) (V.Vector (MailTagSnapshot, MailTagSnapshot))
threadTagModify ops threads server = do
  tids <- threadIds threads
  flip runCommand server $ \db -> do
    msgs <- Compose
            <$> traverse (Notmuch.messages <=< getThread db) tids
    changes <- for msgs $ \msg -> do
      before <- liftIO $
        MailTagSnapshot
          <$> Notmuch.messageId msg
          <*> Notmuch.threadId msg
          <*> Notmuch.tags msg
      let after = tagItem ops before
      when (((/=) `on` (S.fromList . view tags)) before after) $
        Notmuch.messageSetTags (view tags after) msg
      pure (before, after)
    pure . V.fromList . toList $ changes

messageToMail :: Notmuch.Message a mode -> IO NotmuchMail
messageToMail m = do
  tgs <- Notmuch.tags m
  NotmuchMail
    <$> (fixupWhitespace . decodeLenient . fromMaybe "" <$> Notmuch.messageHeader "Subject" m)
    <*> (decodeLenient . fromMaybe "" <$> Notmuch.messageHeader "From" m)
    <*> Notmuch.messageDate m
    <*> pure tgs
    <*> Notmuch.messageId m
    <*> Notmuch.threadId m

-- | Retrieve thread by ID.  libnotmuch does not provide a direct
-- way to query a thread.  Perform a general query and pop the
-- first result, or fail if the result is empty.
--
getThread
  :: (MonadError Error m, MonadIO m)
  => Notmuch.Database a
  -> Notmuch.ThreadId
  -> m (Notmuch.Thread a)
getThread db tid = do
  t <- Notmuch.query db (Notmuch.Thread tid) >>= Notmuch.threads
  maybe (throwError (ThreadNotFound tid)) pure (firstOf folded t)

indexFilePath :: Call2 FilePath [Notmuch.Tag] ()
indexFilePath path tags_ = runCommand $ \db ->
  Notmuch.indexFile db path >>= Notmuch.messageSetTags tags_

unindexFilePath :: Call FilePath ()
unindexFilePath path = runCommand $ \db ->
  void $ Notmuch.removeFile db path *> tryIO (System.Directory.removeFile path)

---
--- Helper functions
---

fixupWhitespace :: T.Text -> T.Text
fixupWhitespace = T.map f . T.filter (/= '\n')
  where f '\t' = ' '
        f c = c

-- | Get message by message ID, throwing MessageNotFound if not found
--
getMessage
  :: (MonadError Error m, MonadIO m)
  => Notmuch.Database mode -> Notmuch.MessageId -> m (Notmuch.Message 0 mode)
getMessage db msgId =
  Notmuch.findMessage db msgId
  >>= maybe (throwError (MessageNotFound msgId)) pure
