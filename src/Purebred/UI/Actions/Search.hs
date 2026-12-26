-- This file is part of purebred
-- Copyright (C) 2017-2026 Róman Joost and Fraser Tweedale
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
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Actions.Search
  ( reloadList
  , cycleThreadSort
  , searchRelated
  , applySearch
  , runSearch
  , listLengthNotifier
  ) where

import Brick.BChan (BChan, writeBChan)
import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.STM
  (atomically, newEmptyTMVarIO, newTVarIO, readTVar, takeTMVar, tryPutTMVar, writeTVar)
import Control.Lens
  (firstOf, preuse, to, use, uses, _Just, assign, modifying, Field2(_2))
import Control.Monad (void)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Monad.State (MonadState)
import Data.Foldable (traverse_)
import Data.Time (getCurrentTime)
import Purebred.Types
  (Sort(SortNewestFirst, SortOldestFirst, SortMessageId, SortUnsorted)
  , ViewName(Threads), Name(ListOfThreads), PurebredEvent(NotifyNumThreads)
  , ListLength(..), Generation, nextGeneration, mergeListLength, Action(Action)
  , AppState, listList, listLength, miThreads, miMarkedThreads, miListOfThreads
  , miListOfThreadsGeneration, miListNotifier, miSearchThreadsEditor
  , nmThreadLoadStrategy, nmThreadSort, confNotmuch, asConfig, bChan, storageServer
  , asThreadsView, asLocalTime, thAuthors)
import Purebred.Types.Error (Error(InvalidQueryError))
import Purebred.UI.Notifications (showError)
import qualified Purebred.Storage.Client
import qualified Brick.Haskeline as HB
import qualified Brick.Widgets.List as L
import qualified Data.Text as T

-- | Reloads the list of threads by executing the notmuch query given
-- by the search widget.
--
reloadList :: Action 'Threads 'ListOfThreads ()
reloadList = Action ["reload list of threads"] applySearch

-- | Cycle through thread sort orders and rerun the current search.
cycleThreadSort :: Action 'Threads 'ListOfThreads ()
cycleThreadSort = Action ["cycle thread sort order"] $ do
  modifying (asConfig . confNotmuch . nmThreadSort) next
  applySearch
  where
    next SortNewestFirst = SortOldestFirst
    next SortOldestFirst = SortMessageId
    next SortMessageId = SortUnsorted
    next SortUnsorted = SortNewestFirst

-- | Search related mails sent from the same authors.
--
searchRelated :: Action 'Threads 'ListOfThreads ()
searchRelated = Action ["search related mail"] $ do
  authors <- preuse (asThreadsView . miThreads . listList . to L.listSelectedElement . _Just . _2 . _2 . thAuthors . traverse)
  case firstOf traverse authors of
    Nothing -> runExceptT (throwError (InvalidQueryError "No authors availabe to perform search"))
      >>= either showError (const $ pure ())
    Just searchterm -> do
      w <- use (asThreadsView . miSearchThreadsEditor)
      liftIO $ HB.setLine (T.unpack searchterm) w
      runSearch searchterm


-- | Take the notmuch query given by the user and update the
-- 'AppState' with notmuch query result.
--
applySearch :: (MonadIO m, MonadState AppState m) => m ()
applySearch = do
  w <- use (asThreadsView . miSearchThreadsEditor)
  liftIO $ HB.submitLine w

runSearch :: (MonadIO m, MonadState AppState m) => T.Text -> m ()
runSearch searchterms = do
  server <- use storageServer
  nextGen <- uses (asThreadsView . miListOfThreadsGeneration) nextGeneration
  chan <- use bChan
  strategy <- use (asConfig . confNotmuch . nmThreadLoadStrategy)
  order <- use (asConfig . confNotmuch . nmThreadSort)
  oldNotifier <- use (asThreadsView . miListNotifier)
  (notify, notifier) <- liftIO $ listLengthNotifier chan nextGen
  r <- runExceptT   (Purebred.Storage.Client.getThreads
    strategy order notify searchterms server)
  case r of
    Left e -> do
      liftIO $ killThread notifier
      showError e
    Right threads -> do
      liftIO $ traverse_ killThread oldNotifier
      assign (asThreadsView . miListNotifier) (Just notifier)
      liftIO getCurrentTime >>= assign asLocalTime
      assign (asThreadsView . miListOfThreadsGeneration) nextGen
      modifying (asThreadsView . miListOfThreads) (L.listReplace (fmap (False,) threads) (Just 0))
      assign (asThreadsView . miThreads . listLength) Nothing
      assign (asThreadsView . miMarkedThreads) 0

-- | Coalesce list-length reports behind one sender.
--
-- The Brick event channel is bounded.  A fork per chunk would leave one
-- blocked thread per report when the UI is forcing a large lazy list.
listLengthNotifier
  :: BChan PurebredEvent
  -> Generation
  -> IO (ListLength -> IO (), ThreadId)
listLengthNotifier chan generation = do
  latest <- newTVarIO Nothing
  wake <- newEmptyTMVarIO
  tid <- forkIO $ sendLatest latest wake
  pure
    ( \new -> atomically $ do
        old <- readTVar latest
        let merged = Just $ maybe new (\n -> mergeListLength (Just n) new) old
        writeTVar latest merged
        void $ tryPutTMVar wake ()
    , tid
    )
  where
    sendLatest latest wake = do
      current <- atomically $ do
        takeTMVar wake
        n <- readTVar latest
        writeTVar latest Nothing
        pure n
      case current of
        Nothing -> sendLatest latest wake
        Just n -> do
          writeBChan chan (NotifyNumThreads n generation)
          case n of
            Exact _ -> pure ()
            AtLeast _ -> sendLatest latest wake
