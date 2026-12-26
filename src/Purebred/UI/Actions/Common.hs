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
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Actions.Common
  ( HasEditor(..)
  , HasName(..)
  , HasViewName(..)
  , hide
  , unhide
  , stateSuspendAndResume
  , selectedItemHelper
  , switchMode'
  ) where

import Control.Lens (use, _Just, assign, modifying, At(at), Ixed(ix), Getting, Lens')
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Monad.State (MonadState(get), StateT, execStateT)
import Purebred.Types
  (ViewState(..), ViewName(FileBrowser, ComposeView, Help, ViewMail, Threads)
  , Name(ConfirmDialog, MailAttachmentOpenWithEditor, MailListOfAttachments
  , ManageFileBrowserSearchPath, ListOfFiles, ComposeListOfAttachments
  , ScrollingHelpView, ListOfThreads, ScrollingMailView, SearchThreadsEditor
  , ListOfMails, SaveToDiskPathEditor, ManageThreadTagsEditor
  , ScrollingMailViewFindWordEditor, MailAttachmentPipeToEditor, ManageMailTagsEditor
  , ComposeSubject, ComposeBcc, ComposeCc, ComposeTo, ComposeFrom), veState, vLayers
  , vFocus, vsViews, vsFocusedView, AppState, miMailTagsEditor, miThreadTagsEditor
  , mvSaveToDiskPath, mvPipeCommand, mvFindWordEditor, cFrom, cTo, cCc, cBcc, cSubject
  , logSink, asThreadsView, asMailView, asCompose, asViews)
import Purebred.UI.Notifications (showWarning)
import Purebred.UI.Widgets (editEditorL)
import qualified Brick
import qualified Brick.Focus as Brick
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Data.Text.Lazy as LT
import qualified Brick.Types as T
import qualified Data.Text as T

-- | Abstraction to access editors (via it's lens) in the current
-- context with a proxy type.
--
class HasEditor (n :: Name) where
  editorL :: Lens' AppState (E.Editor T.Text Name)

instance HasEditor 'ComposeFrom where
  editorL = asCompose . cFrom . editEditorL

instance HasEditor 'ComposeTo where
  editorL = asCompose . cTo . editEditorL

instance HasEditor 'ComposeCc where
  editorL = asCompose . cCc . editEditorL

instance HasEditor 'ComposeBcc where
  editorL = asCompose . cBcc . editEditorL

instance HasEditor 'ComposeSubject where
  editorL = asCompose . cSubject . editEditorL

instance HasEditor 'ManageMailTagsEditor where
  editorL = asThreadsView . miMailTagsEditor

instance HasEditor 'MailAttachmentPipeToEditor where
  editorL = asMailView . mvPipeCommand

instance HasEditor 'ScrollingMailViewFindWordEditor where
  editorL = asMailView . mvFindWordEditor

instance HasEditor 'ManageThreadTagsEditor where
  editorL = asThreadsView . miThreadTagsEditor

instance HasEditor 'SaveToDiskPathEditor where
  editorL = asMailView . mvSaveToDiskPath

hide, unhide :: (MonadState AppState m) => ViewName -> Int -> Name -> m ()
hide = setViewState Hidden
unhide = setViewState Visible

setViewState :: (MonadState AppState m) => ViewState -> ViewName -> Int -> Name -> m ()
setViewState v n i m =
  assign (asViews . vsViews . ix n . vLayers . ix i . ix m . veState) v


-- | Generalisation in order to access the widget name from a phantom
-- type
--
class HasName (a :: Name) where
  name :: Name

instance HasName 'ListOfMails where
  name = ListOfMails

instance HasName 'SearchThreadsEditor where
  name = SearchThreadsEditor

instance HasName 'ScrollingMailView where
  name = ScrollingMailView

instance HasName 'ScrollingMailViewFindWordEditor where
  name = ScrollingMailViewFindWordEditor

instance HasName 'ManageMailTagsEditor where
  name = ManageMailTagsEditor

instance HasName 'ListOfThreads where
  name = ListOfThreads

instance HasName 'ScrollingHelpView where
  name = ScrollingHelpView

instance HasName 'ComposeFrom where
  name = ComposeFrom

instance HasName 'ComposeTo where
  name = ComposeTo

instance HasName 'ComposeCc where
  name = ComposeCc

instance HasName 'ComposeBcc where
  name = ComposeBcc

instance HasName 'ComposeSubject where
  name = ComposeSubject

instance HasName 'ManageThreadTagsEditor where
  name = ManageThreadTagsEditor

instance HasName 'ComposeListOfAttachments where
  name = ComposeListOfAttachments

instance HasName 'ListOfFiles where
  name = ListOfFiles

instance HasName 'ManageFileBrowserSearchPath where
  name = ManageFileBrowserSearchPath

instance HasName 'MailListOfAttachments where
  name = MailListOfAttachments

instance HasName 'MailAttachmentOpenWithEditor where
  name = MailAttachmentOpenWithEditor

instance HasName 'MailAttachmentPipeToEditor where
  name = MailAttachmentPipeToEditor

instance HasName 'ConfirmDialog where
  name = ConfirmDialog

instance HasName 'SaveToDiskPathEditor where
  name = SaveToDiskPathEditor

-- | Allow to switch from the current active view to a different
-- | Generalisation to access the view name from a phantom type. This
-- is useful when switching views.
--
class HasViewName (a :: ViewName) where
  viewname :: ViewName

instance HasViewName 'Threads where
  viewname = Threads

instance HasViewName 'ViewMail where
  viewname = ViewMail

instance HasViewName 'Help where
  viewname = Help

instance HasViewName 'ComposeView where
  viewname = ComposeView

instance HasViewName 'FileBrowser where
  viewname = FileBrowser

-- | Wrapper for 'Brick.suspendAndResume' that runs a
-- @StateT AppState IO a@ computation, instead of a plain @IO a@.
--
stateSuspendAndResume
  :: StateT AppState IO a
  -> T.EventM Name AppState ()
stateSuspendAndResume go =
  get >>= Brick.suspendAndResume . execStateT (go *> get)

-- | Helper function to either show an error if no list item is
-- selected, or apply given action to the item (the result of
-- which is discarded)
--
selectedItemHelper
    :: (Traversable t, L.Splittable t, Semigroup (t a), MonadState AppState m)
    => Getting (L.GenericList n t a) AppState (L.GenericList n t a)
    -> (a -> m b)
    -> m ()
selectedItemHelper l f = do
  item <- use l
  case L.listSelectedElement item of
    Just (_, a) -> void $ f a
    Nothing -> showWarning "No item selected"


switchMode' :: (MonadIO m, MonadState AppState m) => ViewName -> Name -> m ()
switchMode' vn w = do
  sink <- use logSink
  liftIO . sink . LT.pack $
    "focus on " <> show vn <> "/" <> show w
  modifying (asViews . vsFocusedView) (Brick.focusSetCurrent vn)
  assign (asViews . vsViews . at vn . _Just . vFocus) w
