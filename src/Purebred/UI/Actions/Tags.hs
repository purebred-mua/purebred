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

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Actions.Tags
  ( setMailTags
  , setThreadTags
  , undo
  , redo
  , getEditorTagOps
  , updateReadState
  , manageMailTags
  , manageThreadTags
  ) where

import Control.Lens (use, view, modifying, over, Field2(_2))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.State (MonadState)
import Purebred.Storage.Tags (parseTagOps, tagItem)
import Purebred.Types
  (Tag, ViewName(ViewMail, Threads), Name(ScrollingMailView, ListOfThreads)
  , UserMessage, TagOp, NotmuchThread, NotmuchMail, Action(..), AppState
  , miListOfThreads, nmNewTag, confNotmuch, asConfig, asThreadsView, asUndoStack
  , usUndo, usRedo)
import Purebred.UI.Actions.Common (HasEditor(..))
import Purebred.UI.Actions.List (toggledOrSelectedItemHelper)
import Purebred.UI.Notifications (showError)
import Purebred.Undo
  (runReverse, runForward, popApply, applyTagOps, applyTagOpsWithUndo
  , applyThreadTagOpsWithUndo)
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Data.Text as T

-- | Apply given tag operations on the currently selected thread or
-- mail.
--
setMailTags :: [TagOp] -> Action 'ViewMail 'ScrollingMailView ()
setMailTags ops =
    Action
    { _aDescription = ["apply tag operations: " <> T.intercalate ", " (T.pack . show <$> ops) ]
    , _aAction = toggledOrSelectedItemHelper @'ScrollingMailView (manageMailTags ops) (tagItem ops)
    }

setThreadTags :: [TagOp] -> Action 'Threads 'ListOfThreads ()
setThreadTags ops =
    Action
    { _aDescription = ["apply tag operations: " <> T.intercalate ", " (T.pack . show <$> ops) ]
    , _aAction = toggledOrSelectedItemHelper @'ListOfThreads (manageThreadTags ops) (tagItem ops)
    }

undo :: Action v ctx ()
undo = Action
  ["undo last tagging operation"]
  (popApply (asUndoStack . usUndo) (asUndoStack . usRedo) runReverse "undo")

redo :: Action v ctx ()
redo = Action
  ["redo last tagging operation"]
  (popApply (asUndoStack . usRedo) (asUndoStack . usUndo) runForward "redo")

-- | Retrieve the given tag operations from the given editor widget
-- and parse them.
--
getEditorTagOps :: forall n. (HasEditor n) => AppState -> Either UserMessage [TagOp]
getEditorTagOps s =
  let contents = (foldr (<>) "" $ E.getEditContents $ view (editorL @n) s)
  in parseTagOps contents

-- | Tag the currently selected mail as /read/. This is reflected as a
-- visual change in the UI.
--
updateReadState :: (MonadState AppState m, MonadIO m) => (Tag -> TagOp) -> m ()
updateReadState con = do
  -- Also update the thread to reflect the change. We used
  -- to pull the thread out of the database again when we
  -- navigated back to the index of threads, but does not
  -- always garantee an updated tag list. See #249
  op <- con <$> use (asConfig . confNotmuch . nmNewTag)
  toggledOrSelectedItemHelper
    @'ScrollingMailView
    (apply [op])
    (tagItem [op])
  modifying (asThreadsView . miListOfThreads) (L.listModify (over _2 $ tagItem [op]))
  where
    apply :: (Traversable t, MonadIO m, MonadState AppState m) => [TagOp] -> t NotmuchMail -> m ()
    apply ops ms = do
        applyTagOps ops ms >>= \case
          Left e -> showError e
          Right _ -> pure ()

manageMailTags ::
     (Traversable t, MonadIO m, MonadState AppState m)
  => [TagOp]
  -> t NotmuchMail
  -> m ()
manageMailTags ops ms = do
  result <- applyTagOpsWithUndo ops ms
  case result of
    Left e -> showError e
    Right _ -> pure ()

manageThreadTags ::
     (Traversable t, MonadIO m, MonadState AppState m)
  => [TagOp]
  -> t NotmuchThread
  -> m ()
manageThreadTags ops ts = do
  applyThreadTagOpsWithUndo ops ts >>= either showError pure
