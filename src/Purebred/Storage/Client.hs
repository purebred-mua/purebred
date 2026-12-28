-- This file is part of purebred
-- Copyright (C) 2022-2026 Fraser Tweedale and Róman Joost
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
  , messageTagModifyById
  , messageTagRestore
  , mailFilepath
  , indexFilePath
  , unindexFilePath
  , reindexFilePath

  -- * Re-exports
  , Server
  ) where

import Control.Concurrent (ThreadId, forkIO)
import Control.Exception (evaluate)
import Control.Monad.Catch (MonadMask, bracket, finally)
import Control.Concurrent.STM (atomically , newEmptyTMVarIO, readTMVar)
import Control.Concurrent.STM (TVar, readTVarIO)
import Control.Lens (firstOf, folded, view)
import Control.Monad (unless, void, when)
import Control.Monad.Except
  (ExceptT, MonadError, catchError, liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as B
import Data.Foldable (toList, traverse_)
import Data.Word (Word8)
import Data.Function (on)
import Data.IORef
  (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Traversable (for)
import qualified System.Directory
import System.IO.Unsafe (unsafeInterleaveIO)
import Foreign.ForeignPtr
  (ForeignPtr, mallocForeignPtr, touchForeignPtr)
import GHC.ForeignPtr (addForeignPtrConcFinalizer)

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
    enqueue server $ WithReadWriteDatabase core (Just box)
    atomically $ readTMVar box
  liftEither result

runReadCommand
  :: (MonadError Error m, MonadIO m)
  => (Notmuch.Database Notmuch.RO -> ExceptT Error IO a)
  -> Server
  -> m a
runReadCommand core server = do
  result <- liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ WithReadOnlyDatabase core (Just box)
    atomically $ readTMVar box
  liftEither result

runMutatingCommand
  :: (MonadError Error m, MonadIO m)
  => (Notmuch.Database Notmuch.RW -> ExceptT Error IO a)
  -> Server
  -> m a
runMutatingCommand core server = do
  result <- liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ MutateDatabase core box
    atomically $ readTMVar box
  liftEither result

leaseReadCommand
  :: (MonadIO m, MonadError Error m)
  => (Notmuch.Database Notmuch.RO -> ExceptT Error IO a)
  -> Server
  -> m (ReadCursor a)
leaseReadCommand core server = do
  result <- liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ LeaseReadOnlyDatabase core box
    atomically $ readTMVar box
  liftEither result

runServerCommand
  :: (MonadIO m, MonadError Error m)
  => ExceptT Error IO a -> Server -> m a
runServerCommand core server = do
  result <- liftIO $ do
    box <- newEmptyTMVarIO
    enqueue server $ RunOnServer core (Just box)
    atomically $ readTMVar box
  liftEither result

-- | Enqueue command and return immediately, discarding result
_sendCommand
  :: (MonadIO m)
  => (Notmuch.Database Notmuch.RW -> ExceptT Error IO a) -> Server -> m ()
_sendCommand core server =
  void . liftIO . enqueue server $ WithReadWriteDatabase core Nothing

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
    enqueue server $ WithReadWriteDatabase core (Just box)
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
messageTagModify ops msgs = runMutatingCommand $ \db ->
  for msgs $ \m -> do
    let m' = tagItem ops m
    when (((/=) `on` (S.fromList . view tags)) m m') $ do
      msg <- getMessage db (view mailId m')
      liftIO $
        Notmuch.messageSetTags (view tags m') msg
          `finally` Notmuch.messageClose msg
    pure m'

messageTagModifyById ::
  Call2 [TagOp] B.ByteString (MailTagSnapshot, MailTagSnapshot)
messageTagModifyById ops messageId = runMutatingCommand $ \db -> do
  bracket
    (getMessage db messageId)
    (liftIO . Notmuch.messageClose)
    (\msg -> do
        before <-MailTagSnapshot
            <$> Notmuch.messageId msg
            <*> Notmuch.threadId msg
            <*> Notmuch.tags msg
        let new = tagItem ops before
        liftIO $ Notmuch.messageSetTags (view tags new) msg
        pure (before, new)
        )

-- | Restore saved tags without comparing against the snapshot itself.
messageTagRestore :: (Traversable t) => Call (t MailTagSnapshot) (t MailTagSnapshot)
messageTagRestore msgs = runMutatingCommand $ \db ->
  for msgs $ \m -> do
    msg <- getMessage db (snapshotMailId m)
    liftIO $
      Notmuch.messageSetTags (snapshotTags m) msg
        `finally` Notmuch.messageClose msg
    pure m

-- | Returns the absolute path to the email. Typically used by the
-- email parser.
--
mailFilepath :: Call NotmuchMail FilePath
mailFilepath m = runCommand $ \db ->
  getMessage db (view mailId m) >>= \msg ->
    liftIO $ Notmuch.messageFilename msg `finally` Notmuch.messageClose msg

-- | Return the number of messages for the given free-form search term
countMessages :: Call T.Text Int
countMessages expr = runCommand $ \db ->
  withQuery db (Notmuch.Bare $ T.unpack expr)
    Notmuch.queryCountMessages

-- | Creates a collection of threads in the requested sort order from a
-- free-form search term.
--
-- The result is lazy, but libnotmuch/Xapian/talloc are not thread
-- safe, so the libnotmuch calls that produce each chunk run on the
-- server.  The server owns a cursor over the thread iterator.
getThreads
  :: ThreadLoadStrategy
  -> Notmuch.Sort
  -> (ListLength -> IO ())
  -> Call T.Text (Items NotmuchThread)
getThreads strategy order notify expr server = case strategy of
  Eager -> getThreadsEager order notify expr server
  Lazy -> getThreadsLazy order notify expr server

getThreadsEager
  :: Notmuch.Sort -> (ListLength -> IO ()) -> Call T.Text (Items NotmuchThread)
getThreadsEager order notify expr server =
  runReadCommand (\db ->
    withQuery db (Notmuch.Bare $ T.unpack expr) $ \query -> do
      Notmuch.querySetSort order query
      threads <- Notmuch.threads query
      xs <- liftIO $ traverse
        (\thread -> threadToThread thread `finally` Notmuch.threadClose thread)
        threads
      liftIO $ notify (Exact (length xs))
      pure $ fromList (max 1 (length xs)) xs) server

getThreadsLazy
  :: Notmuch.Sort -> (ListLength -> IO ()) -> Call T.Text (Items NotmuchThread)
getThreadsLazy order notify expr server = do
  ReadCursor value release epoch revision revisionCheck <- leaseReadCommand (\db -> do
    query <- Notmuch.query db (Notmuch.Bare $ T.unpack expr)
    Notmuch.querySetSort order query
    ts <- Notmuch.threads query `catchError` \err ->
      liftIO (Notmuch.queryClose query) *> throwError err
    liftIO $ do
      threads <- newIORef ts
      buffered <- newIORef Nothing
      cleaned <- newIORef False
      anchor <- mallocForeignPtr
      pure $ Cursor anchor
        (NativeCursor query threads buffered cleaned Nothing Nothing)) server
  let cursor@(Cursor anchor native) =
        case value of
          Cursor anchor' state ->
            Cursor anchor' state
              { cursorEpoch = Just epoch
              , cursorRevision = Just (revision, revisionCheck)
              }
  liftIO $ addForeignPtrConcFinalizer
    anchor
    (enqueue server $ RunOnServer
      (liftIO (cleanupCursor native) *> liftIO release)
      Nothing)
  liftIO . fmap (fromList chunkSize) $
    lazyChunks notify server cursor release 0

chunkSize :: Int
chunkSize = 128

data Cursor
  = Cursor (ForeignPtr Word8) NativeCursor

-- | Native objects owned by one lazy search.
--
-- The foreign pointer in 'Cursor' is a lifetime anchor.  Its concurrent
-- finalizer only enqueues cleanup on the storage server; it never calls
-- libnotmuch itself.  This lets an abandoned partial search release its
-- query and database without running native destruction on a GC worker.
-- A lexical resource scope such as 'bracket' cannot be used because the
-- lazy list escapes into the UI, while an explicit lease would require
-- every list replacement and UI exit path to close the cursor reliably.
-- The foreign pointer gives that escaping value a GC-aware lifetime while
-- preserving serialized native cleanup.
data NativeCursor = NativeCursor
  { cursorQuery :: Notmuch.Query Notmuch.RO
  , cursorThreads :: IORef [Notmuch.Thread Notmuch.RO]
  , cursorBuffered :: IORef (Maybe (Notmuch.Thread Notmuch.RO))
  , cursorCleaned :: IORef Bool
  , cursorEpoch :: Maybe (TVar Int, Int)
  , cursorRevision
      :: Maybe (DatabaseRevision, IO (Either Error DatabaseRevision))
  }

cleanupCursor :: NativeCursor -> IO ()
cleanupCursor state = do
  first <- atomicModifyIORef' (cursorCleaned state) (\old -> (True, not old))
  when first $ do
    buffered <- atomicModifyIORef'
      (cursorBuffered state)
      (\old -> (Nothing, old))
    traverse_ Notmuch.threadClose buffered
    writeIORef (cursorThreads state) []
    Notmuch.queryClose (cursorQuery state)

-- | Runs on the server thread. Advances the cursor.  The flag is
-- set when the cursor has no more threads.
--
-- The anchor is touched on both sides of the native work so it cannot
-- become unreachable while the query iterator is being advanced.
nextChunk
  :: Cursor -> ExceptT Error IO ([NotmuchThread], ChunkStatus)
nextChunk (Cursor anchor native) = liftIO $ do
  touchForeignPtr anchor
  let epoch = cursorEpoch native
  currentEpoch <- maybe (pure 0) (readTVarIO . fst) epoch
  revisionChanged <- case cursorRevision native of
    Nothing -> pure False
    Just (initial, check) -> check >>= pure . either (const True) (/= initial)
  if maybe False ((/= currentEpoch) . snd) epoch || revisionChanged
    then cleanupCursor native *> touchForeignPtr anchor *>
      pure ([], Invalidated)
    else do
      _ <- atomicModifyIORef'
        (cursorBuffered native)
        (\old -> (Nothing, old))
      (h, t) <- splitAt chunkSize <$> readIORef (cursorThreads native)
      writeIORef (cursorThreads native) t
      xs <- traverse
        (\thread -> threadToThread thread `finally` Notmuch.threadClose thread)
        h
      done <- evaluate (null t)
      unless done $ case t of
        thread : _ -> writeIORef (cursorBuffered native) (Just thread)
        [] -> pure ()
      when done $ cleanupCursor native
      touchForeignPtr anchor
      pure (xs, if done then Complete else More)

data ChunkStatus = More | Complete | Invalidated

-- | Lazily read the cursor chunk by chunk, reporting the number of
-- threads loaded so far.  The reported length is exact once the
-- cursor is exhausted.  On error the list ends and the length stays
-- a lower bound.
lazyChunks
  :: (ListLength -> IO ()) -> Server -> Cursor -> IO () -> Int
  -> IO [NotmuchThread]
lazyChunks notify server cursor release n = unsafeInterleaveIO $
  runExceptT (runServerCommand (nextChunk cursor) server) >>= \r -> case r of
    Right (xs, Complete) ->
      release *> notify (Exact (n + length xs)) *> pure xs
    Right (xs, Invalidated) ->
      release *> notify (AtLeast n) *> pure xs
    Right (xs, More) -> do
      let n' = n + length xs
      notify (AtLeast n')
      (xs ++) <$> lazyChunks notify server cursor release n'
    Left _ -> do
      _ <- runExceptT $ runServerCommand
        (liftIO $ cleanupCursor (cursorNative cursor)) server
      release
      notify (AtLeast n)
      pure []

cursorNative :: Cursor -> NativeCursor
cursorNative (Cursor _ native) = native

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
  threads <- for tids $ \tid ->
    withThread db tid (liftIO . threadToThread)
  pure . V.fromList . toList $ threads

-- | Returns a vector of *all* messages belonging to a collection of threads
--
getThreadMessages :: (Traversable t) => Call (t NotmuchThread) (V.Vector NotmuchMail)
getThreadMessages threads server = do
  tids <- threadIds threads
  flip runCommand server $ \db -> do
    mails <- fmap concat . for tids $ \tid ->
      withThread db tid $ \thread -> do
        msgs <- Notmuch.messages thread
        liftIO $ traverse
          (\msg -> messageToMail msg `finally` Notmuch.messageClose msg)
          msgs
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
  flip runMutatingCommand server $ \db -> do
    changes <- fmap concat . for tids $ \tid ->
      withThread db tid $ \thread -> do
        msgs <- Notmuch.messages thread
        liftIO $ traverse (\msg ->
          (do
            before <-
              MailTagSnapshot
                <$> Notmuch.messageId msg
                <*> Notmuch.threadId msg
                <*> Notmuch.tags msg
            let after = tagItem ops before
            when (((/=) `on` (S.fromList . view tags)) before after) $
              Notmuch.messageSetTags (view tags after) msg
            pure (before, after))
          `finally` Notmuch.messageClose msg)
          msgs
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
withThread
  :: (MonadMask m, MonadError Error m, MonadIO m)
  => Notmuch.Database a
  -> Notmuch.ThreadId
  -> (Notmuch.Thread a -> m b)
  -> m b
withThread db tid action =
  withQuery db (Notmuch.Thread tid) $ \query -> do
    threads <- Notmuch.threads query
    thread <- maybe (throwError (ThreadNotFound tid)) pure
      (firstOf folded threads)
    bracket
      (pure thread)
      (liftIO . Notmuch.threadClose)
      action

withQuery
  :: (MonadIO m, MonadMask m)
  => Notmuch.Database a
  -> Notmuch.SearchTerm
  -> (Notmuch.Query a -> m b)
  -> m b
withQuery db term action = bracket
  (Notmuch.query db term)
  (liftIO . Notmuch.queryClose)
  action

indexFilePath :: Call2 FilePath [Notmuch.Tag] ()
indexFilePath path tags_ = runMutatingCommand $ \db -> do
  msg <- Notmuch.indexFile db path
  liftIO $ Notmuch.messageSetTags tags_ msg `finally` Notmuch.messageClose msg

unindexFilePath :: Call FilePath ()
unindexFilePath path = runMutatingCommand $ \db ->
  void $ Notmuch.removeFile db path *> tryIO (System.Directory.removeFile path)

-- | Re-index a filepath.
-- This is needed if you overwrite the message
-- contents for an indexed message to avoid stale or duplicate notmuch
-- records.
--
reindexFilePath :: Call2 FilePath [Notmuch.Tag] ()
reindexFilePath path tags_ = runMutatingCommand $ \db -> do
  void $ Notmuch.removeFile db path
  msg <- Notmuch.indexFile db path
  liftIO $ Notmuch.messageSetTags tags_ msg `finally` Notmuch.messageClose msg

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
