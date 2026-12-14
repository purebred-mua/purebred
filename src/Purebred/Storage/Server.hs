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
{-# LANGUAGE LambdaCase #-}

module Purebred.Storage.Server
  (
    Server
  , startServer
  , stopServerForTest
  , enqueue
  , Command
      (WithReadWriteDatabase, MutateDatabase, WithReadOnlyDatabase, LeaseReadOnlyDatabase, RunOnServer)
  , ReadCursor(..)
  , DatabaseRevision
  , ResultBox
  ) where

import Control.Concurrent (ThreadId, forkOS)
import Control.Concurrent.STM
  ( atomically, orElse, retry
  , TMVar, newEmptyTMVar, newEmptyTMVarIO, readTMVar, readTVarIO
  , tryPutTMVar, TVar, newTVarIO, modifyTVar'
  , newTQueue, readTQueue, writeTQueue
  )
import Control.Monad.Catch (bracket, bracketOnError)
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Foreign.C.Types (CULong)

import Control.Concurrent.STM.Delay

import qualified Notmuch

import Purebred.Types.Error (Error)

-- Right now we don't use the ThreadId for anything.
-- But later it may be useful e.g. to detect if the server
-- thread has crashed and restart it.
data Server = Server ThreadId (ServerMessage -> IO ()) (TVar Int)

-- | Enqueue a command
enqueue :: Server -> Command -> IO ()
enqueue (Server _tid sink _) = sink . Execute

type ResultBox a = TMVar (Either Error a)
type DatabaseRevision = (CULong, String)

data Command
  -- | Run an action with the cached read/write database.  The handle
  -- is closed after the idle timeout when no longer needed.
  = forall a. WithReadWriteDatabase (Notmuch.Database Notmuch.RW -> ExceptT Error IO a) (Maybe (ResultBox a))
  -- | Run a mutation and explicitly close the read/write database
  -- before returning.  Closing commits pending writes so a newly
  -- opened read-only handle can immediately observe them.
  | forall a. MutateDatabase (Notmuch.Database Notmuch.RW -> ExceptT Error IO a) (ResultBox a)
  -- | Run an action with a short-lived read-only database which is
  -- closed before the result is returned.
  | forall a. WithReadOnlyDatabase (Notmuch.Database Notmuch.RO -> ExceptT Error IO a) (Maybe (ResultBox a))
  -- | Run an action and lease its read-only database to the returned
  -- cursor.  Releasing the cursor closes the database on the server
  -- thread.
  | forall a. LeaseReadOnlyDatabase (Notmuch.Database Notmuch.RO -> ExceptT Error IO a) (ResultBox (ReadCursor a))
  -- | Run IO on the storage server thread without acquiring a new
  -- database.  Used for advancing or disposing an existing cursor.
  | forall a. RunOnServer (ExceptT Error IO a) (Maybe (ResultBox a))

-- | Internal lifecycle messages consumed by the storage server.
data ServerMessage
  = Execute Command
  -- | Open the cached read/write database during server startup.
  | OpenCachedReadWrite (ResultBox ())
  -- | Close the cached read/write database after its idle timeout.
  | CloseCachedReadWrite
  -- | Close a read-only database whose lease was released.
  | CloseLeasedReadOnly (Notmuch.Database Notmuch.RO)
  | StopForTest (ResultBox ())

data ReadCursor a = ReadCursor
  { cursorValue :: a
  , releaseCursor :: IO ()
  , leaseEpoch :: (TVar Int, Int)
  , leaseRevision :: DatabaseRevision
  , checkLeaseRevision :: IO (Either Error DatabaseRevision)
  }

-- | Default timeout duration (2 seconds)
defaultTimeout :: Int
defaultTimeout = 2 * 1000000

-- | Start database server, given path to database
--
-- Start the server and immediately open the database. Return
-- a @Right Server@ upon success or @Left Error@ upon failure.
--
startServer :: FilePath -> IO (Either Error Server)
startServer dbpath = do
  -- create required STM structures
  (q, ok) <- atomically $ do
    q <- newTQueue
    ok <- newEmptyTMVar
    writeTQueue q (OpenCachedReadWrite ok)
    pure (q, ok)
  databaseEpoch <- newTVarIO 0
  -- define the server loop
  let
    withReadDatabase
      :: FilePath
      -> (Notmuch.Database Notmuch.RO -> ExceptT Error IO b)
      -> IO (Either Error b)
    withReadDatabase path action =
      runExceptT (Notmuch.databaseOpenReadOnly path) >>= \case
        Left err -> pure (Left err)
        Right db ->
          bracket
            (pure db)
            Notmuch.databaseClose
            (runExceptT . action)

    runMutation db core rbox =
      bracket
        (pure db)
        Notmuch.databaseClose
        $ \database -> do
          before <- Notmuch.databaseRevision database
          result <- runExceptT (core database)
          after <- Notmuch.databaseRevision database
          when (before /= after) $
            atomically $ modifyTVar' databaseEpoch (+ 1)
          _ <- atomically $ tryPutTMVar rbox result
          pure ()

    loop :: Maybe (Notmuch.Database Notmuch.RW, Delay) -> IO ()
    loop mDb = do
      command <-
        atomically $
          readTQueue q
          `orElse` maybe retry (fmap (const CloseCachedReadWrite) . waitDelay . snd) mDb

      case (command, mDb) of
        (CloseCachedReadWrite, Just (db, _)) -> do
          Notmuch.databaseClose db
          loop Nothing

        (CloseCachedReadWrite, Nothing) ->
          -- No handle; nothing to do.
          loop Nothing

        (StopForTest rbox, mDb') -> do
          traverse_ Notmuch.databaseClose (fst <$> mDb')
          _ <- atomically $ tryPutTMVar rbox (Right ())
          pure ()

        (CloseLeasedReadOnly db, _) -> do
          Notmuch.databaseClose db
          loop mDb

        (OpenCachedReadWrite rbox, Just _) -> do
          -- Explicit open request, but we already have a db handle.
          -- Nothing to do but write the success signal to the ResultBox.
          -- This is a "shouldn't happen" case so don't update the timer.
          _ <- atomically $ tryPutTMVar rbox (Right ())
          loop mDb

        (OpenCachedReadWrite rbox, Nothing) ->
          -- Explicit open request, and we do not have a handle.
          -- Open the database and put the handle in the ResultBox.
          -- Start a close timer.
          runExceptT (Notmuch.databaseOpen dbpath) >>= \case
            Left err -> do
              _ <- atomically $ tryPutTMVar rbox (Left err)
              loop Nothing
            Right db -> do
              _ <- atomically $ tryPutTMVar rbox (Right ())
              delay <- newDelay defaultTimeout
              loop $ Just (db, delay)

        (Execute (WithReadOnlyDatabase core mrbox), _) -> do
          result <- withReadDatabase dbpath core
          traverse_ (\rbox -> atomically (tryPutTMVar rbox result)) mrbox
          loop mDb

        (Execute (LeaseReadOnlyDatabase core rbox), _) -> do
          result <- runExceptT (Notmuch.databaseOpenReadOnly dbpath) >>= \case
            Left err -> pure (Left err)
            Right db ->
              bracketOnError
                (pure db)
                Notmuch.databaseClose
                (runExceptT . core)
              >>= \case
                Left err' -> do
                  Notmuch.databaseClose db
                  pure (Left err')
                Right value -> do
                  dbRef <- newIORef (Just db)
                  -- The caller receives no database handle.  Releasing the
                  -- lease enqueues its explicit close on the server thread.
                  let release = void $
                        atomicModifyIORef' dbRef (\old -> (Nothing, old))
                        >>= \maybeDb ->
                          traverse_
                            (atomically . writeTQueue q . CloseLeasedReadOnly)
                            maybeDb
                  epoch <- readTVarIO databaseEpoch
                  revision <- Notmuch.databaseRevision db
                  let checkRevision =
                        withReadDatabase dbpath
                          (liftIO . Notmuch.databaseRevision)
                  pure $ Right $ ReadCursor value release
                    (databaseEpoch, epoch)
                    revision
                    checkRevision
          _ <- atomically (tryPutTMVar rbox result)
          loop mDb

        (Execute (RunOnServer core mrbox), _) -> do
          result <- runExceptT core
          traverse_ (\rbox -> atomically (tryPutTMVar rbox result)) mrbox
          loop mDb

        (Execute (MutateDatabase core rbox), Nothing) ->
          runExceptT (Notmuch.databaseOpen dbpath) >>= \case
            Left err -> do
              _ <- atomically $ tryPutTMVar rbox (Left err)
              loop Nothing
            Right db -> do
              runMutation db core rbox
              loop Nothing

        (Execute (MutateDatabase core rbox), Just (db, _)) -> do
          runMutation db core rbox
          loop Nothing

        (Execute (WithReadWriteDatabase core mrbox), Nothing) ->
          -- General command, and no active database handle.
          -- Open the database, then run the command.
          runExceptT (Notmuch.databaseOpen dbpath) >>= \case
            Left err -> do
              traverse_ (\rbox -> atomically (tryPutTMVar rbox (Left err))) mrbox
              loop Nothing
            Right db -> do
              r <- runExceptT (core db)
              traverse_ (\rbox -> atomically (tryPutTMVar rbox r)) mrbox
              delay <- newDelay defaultTimeout
              loop $ Just (db, delay)

        (Execute (WithReadWriteDatabase core mrbox), Just (db, delay)) -> do
          -- General command, and we already have a db handle.
          -- Run the command and reset the timer.
          r <- runExceptT (core db)
          traverse_ (\rbox -> atomically (tryPutTMVar rbox r)) mrbox
          updateDelay delay defaultTimeout
          loop $ Just (db, delay)

  -- start the server thread
  tid <- forkOS $ loop Nothing

  -- await the 'ok' ResultBox.  If 'Right ()', replace () with
  -- the Server
  let server = Server tid (atomically . writeTQueue q) databaseEpoch

  atomically . fmap (server <$) $ readTMVar ok

-- | Stop a storage server owned by an integration test.
--
-- Production uses process shutdown.  Read-only leases must be
-- released before calling this function.
stopServerForTest :: Server -> IO (Either Error ())
stopServerForTest server = do
  box <- newEmptyTMVarIO
  case server of
    Server _ sink _ -> sink (StopForTest box)
  atomically $ readTMVar box
