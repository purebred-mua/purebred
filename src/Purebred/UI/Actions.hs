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
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Purebred.UI.Actions (
  -- * Overview
  -- $overview

  -- * Examples
  -- $examples

  -- * Adding new Actions
  -- $new_actions

  Scrollable(..)
  , Completable(..)
  , HasEditor(..)
  , HasName(..)
  -- * Actions

  -- ** Brick Event Loop Actions
  -- $brick_actions
  , quit
  , showAbout
  , edit
  , invokeEditor
  , openWithCommand
  , openSubmittedCommand
  , pipeToCommand

  -- ** Keybinding Actions
  -- $keybinding_actions
  , focus
  , (!*>)
  , done
  , abort
  , noop
  , chain
  , switchView
  , bindAction
  , ifte

  -- ** List specific Actions
  , (?>)
  , (!?>)
  , onListMove
  , listUp
  , listDown
  , listJumpToEnd
  , listJumpToStart
  , reloadList
  , cycleThreadSort
  , toggleListItem
  , untoggleListItems

  -- ** Mail specific Actions
  , displayMail
  , setUnread
  , displayThreadMails
  , toggleHeaders
  , hasActiveCompose
  , setCompositionActive
  , senderReply
  , groupReply
  , attachmentSenderReply
  , attachmentGroupReply
  , encapsulateMail
  , selectNextUnread
  , composeAsNew
  , createAttachments
  , openAttachment
  , setMailTags
  , setThreadTags
  , saveAttachmentToPath
  , searchRelated
  , fromAddressBook
  , fromAddressBookThreads
  , fromAddressBookMail
  , fromAddressBookBCC
  , fromAddressBookCC
  , undo
  , redo

  -- ** Actions for scrolling
  , scrollUp
  , scrollDown
  , scrollPageUp
  , scrollPageDown
  , scrollNextMatch
  , scrollPreviousMatch
  , removeHighlights

  -- ** Actions for composing mails
  , delete

  -- ** Actions only used for a specific widget context
  , handleConfirm
  , fileBrowserToggleFile

  -- ** Debug actions
  , debug

  -- * API
  , runSearch
  , listLengthNotifier
  , initialCompose
  , newComposeFromMail
  ) where

import qualified Brick
import Brick.BChan (BChan, writeBChan)
import qualified Brick.Focus as Brick
import qualified Brick.Types as T
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Brick.Widgets.FileBrowser as FB
import Brick.Widgets.Dialog (dialog, dialogSelection, Dialog)
import Network.Mime (defaultMimeLookup)
import Data.Kind (Type)
import Data.Either (fromRight)
import Data.Bifunctor (first)
import Data.CaseInsensitive (CI)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.Lazy as LT
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LB
import Data.Attoparsec.ByteString.Char8 (parseOnly)
import qualified Data.Attoparsec.Text as AT (parseOnly)
import Data.Vector.Lens (vector)
import Data.List.NonEmpty (NonEmpty(..))
import Data.List (union)
import qualified Data.Vector as Vector
import Prelude hiding (readFile, unlines)
import Data.Maybe (fromMaybe)
import Data.Foldable (fold, toList, traverse_)
import Data.Functor.Identity (Identity(..))
import Data.Functor (($>))
import Control.Lens
       (_Just, to, at, ix, _1, _2, toListOf, traversed,
        filtered, set, over, preview, view, views, (&), firstOf, non, Traversal',
        ASetter', Getting, Lens', folded, assign, modifying, preuse, use, uses
  )
import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.STM
  ( atomically, newEmptyTMVarIO, newTVarIO, readTVar
  , takeTMVar, tryPutTMVar, writeTVar
  )
import qualified Control.Concurrent.Async as Async
import Control.Monad (when, void, (>=>))
import Control.Monad.Reader (runReaderT)
import Control.Monad.State
  ( MonadState, StateT, execStateT, get, gets, modify, put )
import Control.Monad.Catch (MonadCatch, MonadMask, catch)
import Control.Monad.Except (runExceptT, MonadError, throwError, liftEither)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Exception (IOException)
import Data.Text.Zipper
       (insertMany, currentLine, gotoEOL, clearZipper)
import Data.Time (getCurrentTime, getZonedTime)
import System.Directory (doesPathExist)
import System.Random (getStdRandom, uniform)

import qualified Data.IMF.Text as AddressText
import Data.MIME
import qualified Purebred.Storage.Client
import Purebred.Undo
  (applyTagOps, applyTagOpsWithUndo, applyThreadTagOpsWithUndo
  , popApply, runForward, runReverse, reconcileTags, recordTagChanges)
import Purebred.Storage.Mail
       ( parseMail, toQuotedMail, entityToDisplay, findAutoview
       , entityToBytes, toMIMEMessage, takeFileName, bodyToDisplay
       , writeEntityToPath)
import Purebred.UI.Views
       (mailView, toggleLastVisibleWidget, indexView, resetView)
import Purebred.Plugin.Internal
import Purebred.Storage.Tags (hasTag, parseTagOps, tagItem)
import Purebred.System (tryIO)
import Purebred.System.Process
import Purebred.Types
import Purebred.Types.Error
import Purebred.Parser.Address (parseMailboxList, parseAddressList)
import Purebred.Types.Items
import Purebred.Types.Mailcap
  ( CopiousOutput(..), MakeProcess(..), MailcapHandler(..)
  , mailcapHandlerToEntityCommand
  )
import Purebred.Types.Presentation
import Purebred.UI.Notifications
  ( makeWarning, showError, showWarning, showInfo, showUserMessage )
import Purebred.UI.Utils (safeLast)
import Purebred.UI.Widgets
  ( StatefulEditor, statefulEditor, editEditorL, revertEditorState, saveEditorState )
import Purebred.Storage.AddressBook (queryAddresses)

import qualified Brick.Haskeline as HB


{- $overview

Actions are composible functions. They can be sequenced and used in 'Keybinding's.

-}

{- $examples

This keybinding registered to backspace, scrolls a page up and
continues with the event loop:

@
'Keybinding' (EvKey KBS []) 'scrollPageUp'
@

This keybinding is used to change the view and focus to a different widget:

@
'Keybinding' (EvKey KEsc []) (switchView @@''Threads' @@''ListOfThreads')
@
-}

{- $new_actions
New 'Action's are typically added when creating a 'Keybinding'
first. Keep the 'Action' specific to the view and widget
(e.g. 'displayMail', or 'displayThreadMails'). You can access the full
'AppState' in the Action's function including 'IO' (see
'createAttachments' as an example).
-}

-- | Scrollable is an abstraction over Brick's viewport scroller in
-- order to support viewing larger amounts of text.
--
class Scrollable (n :: Name) where
  makeViewportScroller :: Brick.ViewportScroll Name

instance Scrollable 'ScrollingMailView where
  makeViewportScroller = Brick.viewportScroll ScrollingMailView

instance Scrollable 'ScrollingHelpView where
  makeViewportScroller = Brick.viewportScroll ScrollingHelpView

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

-- | Contexts that have a navigable (Brick) list
class HasList (n :: Name) where
  type T n :: Type -> Type
  type E n
  list :: Lens' AppState (L.GenericList Name (T n) (E n))

instance HasList 'ListOfThreads where
  type T 'ListOfThreads = Items
  type E 'ListOfThreads = Toggleable NotmuchThread
  list = asThreadsView . miListOfThreads

instance HasList 'ListOfMails where
  type T 'ListOfMails = Vector.Vector
  type E 'ListOfMails = Toggleable NotmuchMail
  list = asThreadsView . miListOfMails

instance HasList 'ScrollingMailView where
  type T 'ScrollingMailView = Vector.Vector
  type E 'ScrollingMailView = Toggleable NotmuchMail
  list = asThreadsView . miListOfMails

instance HasList 'ComposeListOfAttachments where
  type T 'ComposeListOfAttachments = Vector.Vector
  type E 'ComposeListOfAttachments = MIMEMessage
  list = asCompose . cAttachments

instance HasList 'MailListOfAttachments where
  type T 'MailListOfAttachments = Vector.Vector
  type E 'MailListOfAttachments = WireEntity
  list = asMailView . mvAttachments

-- | contexts which have selectable items in a list
class
  ( HasList (n :: Name)
  , Traversable (T n)
  , L.Splittable (T n)
  , Semigroup (T n (E n))
  ) =>
      HasToggleableList n
  where

  type Inner n
  toggleState :: Lens' (E n) Bool
  inner :: Lens' (E n) (Inner n)
  markedCount :: Lens' AppState Int

  toggle :: T.EventM Name AppState ()
  toggle = do
    selected <- preuse (list @n . L.listSelectedElementL . toggleState @n)
    case selected of
      Nothing -> pure ()
      Just marked -> do
        modifying (list @n . L.listSelectedElementL . toggleState @n) not
        modifying (markedCount @n) (+ if marked then -1 else 1)

untoggleAll :: forall n m. (HasToggleableList n, MonadState AppState m) => m ()
untoggleAll = do
  assign (list @n . traversed . toggleState @n) False
  assign (markedCount @n) 0

-- | Traversal of selected items.
toggledItemsL :: forall n. (HasToggleableList n) => Traversal' AppState (Inner n)
toggledItemsL = list @n . traversed . filtered (view (toggleState @n)) . inner @n

instance HasToggleableList 'ListOfThreads where
  type Inner 'ListOfThreads = NotmuchThread
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedThreads

instance HasToggleableList 'ListOfMails where
  type Inner 'ListOfMails = NotmuchMail
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedMails

instance HasToggleableList 'ScrollingMailView where
  type Inner 'ScrollingMailView = NotmuchMail
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedMails

-- | A function which is run at the end of a chained sequence of actions.
--
-- For example: the user changes the notmuch search terms to find a
-- particular mail. To apply his changes, he 'completes' his typed in
-- text by pressing Enter.
--
class Completable (n :: Name) where
  type CompletableResult n
  type CompletableResult n = ()
  complete :: T.EventM Name AppState (CompletableResult n)

instance Completable 'SearchThreadsEditor where
  complete = applySearch

instance Completable 'ManageMailTagsEditor where
  type CompletableResult 'ManageMailTagsEditor = Bool
  complete = do
    s <- get
    case getEditorTagOps @'ManageMailTagsEditor s of
        Left ms -> showUserMessage ms *> pure False
        Right ops -> do
            modifying (asThreadsView . miListOfThreads) (L.listModify (over _2 (tagItem ops)))
            toggledOrSelectedItemHelper
              @'ScrollingMailView
              (manageMailTags ops)
              (tagItem ops)
            modify (toggleLastVisibleWidget ManageMailTagsEditor)
            hide ViewMail 0 ManageMailTagsEditor
            modifying (asThreadsView . miMailTagsEditor . E.editContentsL) clearZipper
            pure True

instance Completable 'ComposeListOfAttachments where
  type CompletableResult 'ComposeListOfAttachments = Bool
  complete = sendMail

hide, unhide :: (MonadState AppState m) => ViewName -> Int -> Name -> m ()
hide = setViewState Hidden
unhide = setViewState Visible

setViewState :: (MonadState AppState m) => ViewState -> ViewName -> Int -> Name -> m ()
setViewState v n i m =
  assign (asViews . vsViews . ix n . vLayers . ix i . ix m . veState) v

completeAddressField
  :: Lens' Compose (StatefulEditor T.Text Name)
  -> (T.Text -> Either String a)
  -> T.EventM Name AppState ()
  -> T.EventM Name AppState Bool
completeAddressField editor parser onSuccess = do
  input <- uses (asCompose . editor . editEditorL . E.editContentsL) currentLine
  case parser input of
    Left err -> showError (ParseError err) *> pure False
    Right _ -> onSuccess *> pure True

instance Completable 'ComposeTo where
  type CompletableResult 'ComposeTo = Bool
  complete = completeAddressField cTo parseAddressList $ do
    hide ComposeView 1 ComposeTo
    hide ViewMail 0 ComposeTo

instance Completable 'ComposeCc where
  type CompletableResult 'ComposeCc = Bool
  complete = completeAddressField cCc parseAddressList $ do
    hide ComposeView 1 ComposeCc
    hide ViewMail 0 ComposeCc

instance Completable 'ComposeBcc where
  type CompletableResult 'ComposeBcc = Bool
  complete = completeAddressField cBcc parseAddressList $ do
    hide ComposeView 1 ComposeBcc
    hide ViewMail 0 ComposeBcc

instance Completable 'ComposeFrom where
  type CompletableResult 'ComposeFrom = Bool
  complete = completeAddressField cFrom parseMailboxList $
    hide ComposeView 1 ComposeFrom

instance Completable 'ComposeSubject where
  complete = hide ComposeView 1 ComposeSubject

instance Completable 'ConfirmDialog where
  complete = hide ComposeView 0 ConfirmDialog

-- | Applying tag operations on threads
-- Note: notmuch does not support adding tags to threads themselves, instead we'll
-- apply all tag operations on mails in the thread. Instead of reloading the
-- thread, we'll apply all tag operations on the thread type as well, which are
-- not persisted to the database. This strategy is faster since it does not need
-- any database access above tagging mails, but it could pose a problem if tags
-- don't show up in the UI.
--
instance Completable 'ManageThreadTagsEditor where
  type CompletableResult 'ManageThreadTagsEditor = Bool
  complete = do
    s <- get
    case getEditorTagOps @'ManageThreadTagsEditor s of
      Left msg -> showUserMessage msg *> pure False
      Right ops -> do
        toggledOrSelectedItemHelper
          @'ListOfThreads
          (manageThreadTags ops)
          (tagItem ops)
        modify (toggleLastVisibleWidget SearchThreadsEditor)
        pure True

instance Completable 'ManageFileBrowserSearchPath where
  complete = fileBrowserSetWorkingDirectory

instance Completable 'MailAttachmentOpenWithEditor where
  complete = hide ViewMail 0 MailAttachmentOpenWithEditor

instance Completable 'MailAttachmentPipeToEditor where
  complete = hide ViewMail 0 MailAttachmentPipeToEditor

instance Completable 'SaveToDiskPathEditor where
  complete = hide ViewMail 0 SaveToDiskPathEditor

instance Completable 'ScrollingMailViewFindWordEditor where
  complete = do
    needle <- uses (asMailView . mvFindWordEditor . E.editContentsL) currentLine
    hide ViewMail 0 ScrollingMailViewFindWordEditor
    bod <- use (asMailView . mvBody)
    let (matchInfo, newBod) = substringSearch bod needle
    assign (asMailView . mvBody) newBod
    assign (asMailView . mvMatchInfo) matchInfo
    -- scrollMatch takes care of render cache
    scrollMatch (const 0)

-- | Generalisation of reset actions, whether they reset editors back to their
-- initial state or throw away composed, but not yet sent mails.
--
class Resetable (v :: ViewName) (n :: Name) where
  reset :: T.EventM Name AppState ()

instance Resetable 'Threads 'SearchThreadsEditor where
  reset = do
    w <- use (asThreadsView . miSearchThreadsEditor)
    liftIO $ HB.cancelLine w

instance Resetable 'ViewMail 'ManageMailTagsEditor where
  reset = modifying (asThreadsView . miMailTagsEditor . E.editContentsL) clearZipper
              *> hide ViewMail 0 ManageMailTagsEditor

instance Resetable 'Threads 'ManageThreadTagsEditor where
  reset = do
    modifying (asThreadsView . miThreadTagsEditor . E.editContentsL) clearZipper
    modify (toggleLastVisibleWidget SearchThreadsEditor)

instance Resetable 'Threads 'ComposeFrom where
  reset = modify clearMailComposition

instance Resetable 'Threads 'ComposeSubject where
  reset = modify clearMailComposition

instance Resetable 'Threads 'ComposeTo where
  reset :: T.EventM Name AppState ()
  reset = modify clearMailComposition

instance Resetable 'ComposeView 'ComposeFrom where
  reset = do
    modifying (asCompose . cFrom) revertEditorState
    hide ComposeView 1 ComposeFrom

instance Resetable 'ComposeView 'ComposeTo where
  reset = do
    modifying (asCompose . cTo) revertEditorState
    hide ComposeView 1 ComposeTo

instance Resetable 'ComposeView 'ComposeCc where
  reset = do
    modifying (asCompose . cCc) revertEditorState
    hide ComposeView 1 ComposeCc

instance Resetable 'ComposeView 'ComposeBcc where
  reset = do
    modifying (asCompose . cBcc) revertEditorState
    hide ComposeView 1 ComposeBcc

instance Resetable 'ComposeView 'ComposeSubject where
  reset = do
    modifying (asCompose . cSubject) revertEditorState
    hide ComposeView 1 ComposeSubject

instance Resetable 'ComposeView 'ComposeListOfAttachments where
  reset = modify clearMailComposition

instance Resetable 'ComposeView 'ConfirmDialog where
  reset = hide ComposeView 0 ConfirmDialog

instance Resetable 'FileBrowser 'ManageFileBrowserSearchPath where
  reset = modifying (asFileBrowser . fbSearchPath) revertEditorState

instance Resetable 'ViewMail 'MailListOfAttachments where
  reset = hide ViewMail 0 MailListOfAttachments

instance Resetable 'ViewMail 'MailAttachmentOpenWithEditor where
  reset = do
    w <- use (asMailView . mvOpenCommand)
    liftIO $ HB.clearLine w
    hide ViewMail 0 MailAttachmentOpenWithEditor

instance Resetable 'ViewMail 'MailAttachmentPipeToEditor where
  reset = do
    modifying (asMailView . mvPipeCommand . E.editContentsL) clearZipper
    hide ViewMail 0 MailAttachmentPipeToEditor

instance Resetable 'ViewMail 'ScrollingMailViewFindWordEditor where
  reset = do
    hide ViewMail 0 ScrollingMailViewFindWordEditor
    resetMatchingWords

instance Resetable 'ViewMail 'ScrollingMailView where
  reset = resetMatchingWords

instance Resetable 'ViewMail 'SaveToDiskPathEditor where
  reset = do
    modifying (asMailView . mvSaveToDiskPath . E.editContentsL) clearZipper
    hide ViewMail 0 SaveToDiskPathEditor

instance Resetable 'ViewMail 'ComposeTo where
  reset = do
    modifying (asCompose . cTo) revertEditorState
    hide ViewMail 0 ComposeTo
    modify clearMailComposition

-- | Reset the composition state for a new mail
--
clearMailComposition :: AppState -> AppState
clearMailComposition s =
    let mailboxes = view (asConfig . confComposeView . cvIdentities) s
    in s
        -- insert default from addresses
        & set asCompose (initialCompose mailboxes)
        -- reset the UI
        -- Note: Only replace the last widget on the Threads view with the
        -- SearchThreadsEditor. This is important if we abort mail composition
        -- when we're still looking at a list of threads. The composition can
        -- also be aborted in the composition editor, with which we would not
        -- want to replace anything. Implement #181 to fix this.
        . toggleLastVisibleWidget SearchThreadsEditor

-- | Generalisation of focus changes between widgets on the same
-- "view" expressed with the mode in the application state.
--
class Focusable (v :: ViewName) (n :: Name) where
  onFocusSwitch :: (MonadState AppState m, MonadIO m) => m ()

instance Focusable 'Threads 'SearchThreadsEditor where
  onFocusSwitch = pure ()

instance Focusable 'Threads 'ManageThreadTagsEditor where
  onFocusSwitch = do
    modifying (asThreadsView . miThreadTagsEditor . E.editContentsL) clearZipper
    modify (toggleLastVisibleWidget ManageThreadTagsEditor)

instance Focusable 'Threads 'ComposeFrom where
  onFocusSwitch = do
    modify (toggleLastVisibleWidget ComposeFrom)
    modifying (asCompose . cFrom . editEditorL) (E.applyEdit gotoEOL)

instance Focusable 'Threads 'ComposeTo where
  onFocusSwitch = modify (toggleLastVisibleWidget ComposeTo)

instance Focusable 'Threads 'ComposeSubject where
  onFocusSwitch = modify (toggleLastVisibleWidget ComposeSubject)

instance Focusable 'Threads 'ListOfThreads where
  onFocusSwitch = pure ()

instance Focusable 'ViewMail 'ManageMailTagsEditor where
  onFocusSwitch = do
    modifying (asThreadsView . miMailTagsEditor . E.editContentsL) clearZipper
    unhide ViewMail 0 ManageMailTagsEditor
    assign (asViews . vsViews . ix ViewMail . vFocus) ManageMailTagsEditor

instance Focusable 'ViewMail 'ScrollingMailView where
  onFocusSwitch = assign (asViews . vsViews . ix ViewMail . vFocus) ScrollingMailView

instance Focusable 'ViewMail 'ScrollingMailViewFindWordEditor where
  onFocusSwitch = do
    modifying (asMailView . mvFindWordEditor . E.editContentsL) clearZipper
    assign (asViews. vsViews . ix ViewMail . vFocus) ScrollingMailViewFindWordEditor
    unhide ViewMail 0 ScrollingMailViewFindWordEditor

instance Focusable 'ViewMail 'ListOfMails where
  onFocusSwitch = assign (asViews . vsViews . ix ViewMail . vFocus) ListOfMails

instance Focusable 'ViewMail 'MailListOfAttachments where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ViewMail . vFocus) MailListOfAttachments
    unhide ViewMail 0 MailListOfAttachments

instance Focusable 'ViewMail 'MailAttachmentOpenWithEditor where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ViewMail . vFocus) MailAttachmentOpenWithEditor
    unhide ViewMail 0 MailAttachmentOpenWithEditor

instance Focusable 'ViewMail 'MailAttachmentPipeToEditor where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ViewMail . vFocus) MailAttachmentPipeToEditor
    unhide ViewMail 0 MailAttachmentPipeToEditor

instance Focusable 'ViewMail 'SaveToDiskPathEditor where
  onFocusSwitch = do
    charsets <- use (asConfig . confCharsets)
    s <- get
    let maybeFilePath = preview (asMailView . mvAttachments . to L.listSelectedElement
                                 . _Just . _2 . contentDisposition . folded . filename charsets) s
        fname = view (non mempty) maybeFilePath
    assign (asViews . vsViews . ix ViewMail . vFocus) SaveToDiskPathEditor
    unhide ViewMail 0 SaveToDiskPathEditor
    modifying (asMailView . mvSaveToDiskPath . E.editContentsL) (insertMany fname . clearZipper)

instance Focusable 'ViewMail 'ComposeTo where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ViewMail . vFocus) ComposeTo
    unhide ViewMail 0 ComposeTo

instance Focusable 'Help 'ScrollingHelpView where
  onFocusSwitch = modifying (asViews . vsFocusedView) (Brick.focusSetCurrent Help)

instance Focusable 'ComposeView 'ComposeListOfAttachments where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeListOfAttachments
    modify (resetView Threads indexView)

instance Focusable 'ComposeView 'ComposeFrom where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeFrom
    modifying (asCompose . cFrom) saveEditorState
    unhide ComposeView 1 ComposeFrom

instance Focusable 'ComposeView 'ComposeTo where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeTo
    modifying (asCompose . cTo) saveEditorState
    unhide ComposeView 1 ComposeTo

instance Focusable 'ComposeView 'ComposeCc where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeCc
    modifying (asCompose . cCc) saveEditorState
    unhide ComposeView 1 ComposeCc

instance Focusable 'ComposeView 'ComposeBcc where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeBcc
    modifying (asCompose . cBcc) saveEditorState
    unhide ComposeView 1 ComposeBcc

instance Focusable 'ComposeView 'ComposeSubject where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ComposeSubject
    modifying (asCompose . cSubject) saveEditorState
    unhide ComposeView 1 ComposeSubject

instance Focusable 'ComposeView 'ConfirmDialog where
  onFocusSwitch = do
    assign (asViews . vsViews . ix ComposeView . vFocus) ConfirmDialog
    unhide ComposeView 0 ConfirmDialog

instance Focusable 'FileBrowser 'ListOfFiles where
  onFocusSwitch = fileBrowserSetWorkingDirectory

instance Focusable 'FileBrowser 'ManageFileBrowserSearchPath where
  onFocusSwitch = pure ()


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
-- view. Instances are view transitions we only permit.
--
class ViewTransition (v :: ViewName) (v' :: ViewName) where
  transitionHook :: AppState -> AppState
  transitionHook = id

instance ViewTransition v v where

instance ViewTransition 'Threads 'ComposeView where

instance ViewTransition 'Help v where

instance ViewTransition v 'Help where

instance ViewTransition 'ComposeView 'Threads where

instance ViewTransition 'ComposeView 'FileBrowser where

instance ViewTransition 'Threads 'ViewMail where
  transitionHook = set (asViews . vsViews . ix ViewMail) mailView

instance ViewTransition 'ViewMail 'ComposeView where

instance ViewTransition 'FileBrowser 'ComposeView where

instance ViewTransition 'ViewMail 'Threads where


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

-- | Cause Brick to terminate the event loop
--
quit :: Action v ctx ()
quit = Action ["quit the application"] Brick.halt

-- | Show release information without changing the current view or focus.
showAbout :: Action v ctx ()
showAbout = Action ["show About Purebred"] $ do
  assign asAboutVisible True
  Brick.vScrollToBeginning (Brick.viewportScroll AboutBody)

-- | Suspends Purebred and invokes the configured editor.
--
invokeEditor :: ViewName -> Name -> Action v ctx ()
invokeEditor n w =
  Action
    ["invoke external editor"]
    (let updatePart t =
              modifying
                (asCompose . cAttachments)
                (\list' -> case L.listSelectedElement list' of
                    Nothing -> L.listInsert 0 (createTextPlainMessage t) list'
                    Just _ -> L.listModify (setTextPlainBody t) list')
         errormsg e =
           (ProcessError $
           "Editor exited abnormally ( " <>
           show e <> " ). Press Esc to continue.")
      in stateSuspendAndResume $
         runExceptT invokeEditor' >>=
         either (\e -> do
                    showError (errormsg e)
                    modify clearMailComposition
                    switchMode' n w
                ) updatePart)

-- | Suspends Purebred to invoke a command for editing an
-- attachment. Currently only supports re-editing the body text of an
-- e-mail.
--
edit :: Action 'ComposeView 'ComposeListOfAttachments ()
edit =
  Action
    ["edit file"]
    (stateSuspendAndResume (editAttachment ComposeView ComposeListOfAttachments))

openAttachment :: Action 'ViewMail ctx ()
openAttachment =
  Action
  { _aDescription = ["open attachment with external command"]
  , _aAction = do
      s <- get
      let
        match ct = firstOf (asConfig . confMailView . mvMailcap . traversed
                            . filtered (`fst` ct)
                            . _2) s
        maybeCommand =
          match
          =<< preview (asMailView . mvAttachments . to L.listSelectedElement . _Just . _2 . headers . contentType) s
      case maybeCommand of
        Just cmd -> openCommand' cmd
        Nothing -> do
          let l = asViews . vsViews . ix ViewMail
          assign (l . vFocus) MailAttachmentOpenWithEditor
          assign (l . vLayers . ix 0 . ix MailAttachmentOpenWithEditor . veState) Visible
  }

-- | Open the selected entity with the command given from the editor widget.
--
openWithCommand :: Action 'ViewMail 'MailAttachmentOpenWithEditor ()
openWithCommand =
  Action
    { _aDescription = ["ask for command to open attachment"]
    , _aAction = do
      w <- use (asMailView . mvOpenCommand)
      liftIO $ HB.submitLine w
    }

openSubmittedCommand :: String -> T.EventM Name AppState ()
openSubmittedCommand cmd =
  case cmd of
    (x:xs) ->
      openCommand' (MailcapHandler (Process (x :| xs) []) IgnoreOutput KeepTempfile)
    [] -> assign asUserMessage (Just $ makeWarning StatusBar "Empty command")

-- | Wrapper for 'Brick.suspendAndResume' that runs a
-- @StateT AppState IO a@ computation, instead of a plain @IO a@.
--
stateSuspendAndResume
  :: StateT AppState IO a
  -> T.EventM Name AppState ()
stateSuspendAndResume go =
  get >>= Brick.suspendAndResume . execStateT (go *> get)

-- | Pipe the selected entity to the command given from the editor widget.
--
pipeToCommand :: Action 'ViewMail 'MailAttachmentPipeToEditor ()
pipeToCommand =
  Action
  { _aDescription = ["pipe to external command"]
  , _aAction = do
      cmd <- uses (asMailView . mvPipeCommand . E.editContentsL) (T.unpack . currentLine)
      stateSuspendAndResume (pipeCommand' cmd)
  }

-- | Save a currently selected attachment to the given path on
-- disk. Shows an error if the path is invalid or can not be written
-- to.
saveAttachmentToPath :: Action 'ViewMail 'SaveToDiskPathEditor ()
saveAttachmentToPath =
  Action
  { _aDescription = ["save attachment to disk"]
  , _aAction =
      selectedItemHelper (asMailView . mvAttachments) $ \ent -> do
        filePath <- uses (asMailView . mvSaveToDiskPath . E.editContentsL) (T.unpack . currentLine)
        runExceptT (writeEntityToPath filePath ent)
          >>= either
            (\e -> do
              showError e
              modifying (asMailView . mvSaveToDiskPath . E.editContentsL) clearZipper )
            (\fp -> showInfo ("Attachment saved to: " <> T.pack fp)
            )
  }

-- | Chain sequences of actions to create a keybinding
--
chain :: Action v ctx a -> Action v ctx b -> Action v ctx b
chain = (*>)

-- | /Special/ form of chain allowing to sequencing actions registered
-- for a different view/widget. This is useful to perform actions on
-- widget focus changes.
--
focus, (!*>) ::
     forall v v' ctx ctx' a b.
     ( Focusable v' ctx'
     , HasName ctx
     , HasViewName v
     , HasName ctx'
     , HasViewName v'
     , ViewTransition v v'
     )
  => Action v ctx a
  -> Action v' ctx' b
  -> Action v ctx b
focus a1 (Action d2 f2) = a1 *> switchView @v' @ctx' *> Action d2 f2
(!*>) = focus

-- | Focus a different view/widget, as specified by type arguments.
--
-- > switchView @'Threads @'ListOfThreads
--
switchView
  :: forall v' ctx' v ctx.
      ( Focusable v' ctx'
      , HasName ctx, HasName ctx'
      , HasViewName v, HasViewName v'
      , ViewTransition v v'
      )
  => Action v ctx ()
switchView = Action [desc] $ do
  sink <- use logSink
  liftIO . sink . LT.pack $ msg
  onFocusSwitch @v' @ctx'
  modify (transitionHook @v @v')
  modifying (asViews . vsFocusedView) (Brick.focusSetCurrent (viewname @v'))
  assign (asViews . vsViews . at (viewname @v') . _Just . vFocus) (name @ctx')
  where
    cur = show (viewname @v) <> "/" <> show (name @ctx)
    next = show (viewname @v') <> "/" <> show (name @ctx')
    msg = "focus switch: " <> cur <> " -> " <> next
    desc = T.pack $ "focus " <> next

-- | Log a debug message
debug :: LT.Text -> Action v ctx ()
debug msg = Action [] $ do
  sink <- use logSink
  liftIO $ sink msg

done :: forall a v. (Completable a) => Action v a (CompletableResult a)
done = Action ["apply"] (complete @a)

-- | Like '(>>=)', but 'Action' does not have a lawful 'Monad' instance.
bindAction :: Action view ctx a -> (a -> Action view ctx b) -> Action view ctx b
bindAction (Action desc go1) f = Action desc $ do
  a <- go1
  let Action _desc go2 = f a
  go2

-- | "If-then-else" action combinator.
-- Updates the description with info about the choice.
ifte
  :: Action view ctx Bool
  -> Action view ctx c
  -> Action view ctx c
  -> Action view ctx c
ifte a@(Action aDesc _) t@(Action tDesc _) f@(Action fDesc _) =
  updateDesc (a `bindAction` \b -> if b then t else f)
  where
  updateDesc (Action _ go) = Action newDesc go
  newDesc = aDesc <> ["(" <> T.pack (show tDesc) <> " OR " <> T.pack (show fDesc) <> ")"]

abort :: forall a v. (Resetable v a) => Action v a ()
abort = Action ["cancel"] (reset @v @a)

-- $keybinding_actions
-- These actions are used to sequence other actions together. Think of
-- it like glue functions.
--

-- | A no-op action can
-- be used at the start of a sequence with an immediate switch of
-- focus to a different widget (see 'focus').
--
noop :: Action v ctx ()
noop = Action mempty (pure ())

scrollUp :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollUp = Action
  { _aDescription = ["scroll up"]
  , _aAction = Brick.vScrollBy (makeViewportScroller @ctx) (-1)
  }

scrollDown :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollDown = Action
  { _aDescription = ["scroll down"]
  , _aAction = Brick.vScrollBy (makeViewportScroller @ctx) 1
  }

scrollPageUp :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollPageUp = Action
  { _aDescription = ["page up"]
  , _aAction = Brick.vScrollPage (makeViewportScroller @ctx) T.Up
  }

scrollPageDown :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollPageDown = Action
  { _aDescription = ["page down"]
  , _aAction = Brick.vScrollPage (makeViewportScroller @ctx) T.Down
  }

scrollNextMatch :: Action v ctx ()
scrollNextMatch =
  Action
    { _aDescription = ["scroll to next match in mail body"]
    , _aAction = scrollMatch (+ 1)
    }

scrollPreviousMatch :: Action v ctx ()
scrollPreviousMatch =
  Action
    { _aDescription = ["scroll to previous match in mail body"]
    , _aAction = scrollMatch (subtract 1)
    }

-- | Scroll to a particular match, the index of which can be calculated
-- from the current index.  So:
--
-- - `(+1)` → scroll to next match
-- - `(-1)` → scroll to previous match
-- - `(const 0)` → scroll to first match
--
-- The result index "wraps" to the size of the match set.
--
-- If the match set is empty, display a warning.
--
scrollMatch :: (Int -> Int) -> T.EventM Name AppState ()
scrollMatch f = do
  Brick.invalidateCacheEntry ScrollingMailView
  matchInfo <- use (asMailView . mvMatchInfo)
  case matchInfo of
    NoSearch      -> showWarning "No search"
    MatchCount 0  -> showWarning "No match"
    MatchCount n  -> do
      i <- use (asMailView . mvSearchIndex)
      let i' = f i `mod` fromIntegral n
      assign (asMailView . mvSearchIndex) i'

-- | Removes any highlighting done by searching in the body text
--
removeHighlights :: Action 'ViewMail 'ScrollingMailView ()
removeHighlights =
  Action
    { _aDescription = ["remove search results highlights"]
    , _aAction = resetMatchingWords
    }

displayMail :: Action 'ViewMail 'ScrollingMailView ()
displayMail =
    Action
    { _aDescription = ["display an e-mail"]
    , _aAction = do
        Brick.vScrollToBeginning (makeViewportScroller @'ScrollingMailView)
        updateStateWithParsedMail
        updateReadState RemoveTag
    }

-- | Sets the mail list to the mails for the selected thread. Does
-- not select a mail; a movement action such as 'displayNextUnread'
-- should follow this action.
--
displayThreadMails :: Action 'Threads 'ListOfThreads ()
displayThreadMails =
    Action
    { _aDescription = ["display an e-mail for threads"]
    , _aAction = do
        -- Update the Application state with all mails found for the
        -- currently selected thread.
        server <- use storageServer
        selectedItemHelper (asThreadsView . miListOfThreads) $ \(_, t) ->
          runExceptT (Purebred.Storage.Client.getThreadMessages (Identity t) server)
            >>= either showError (\vec -> do
              let vec' = fmap (False,) vec
              modifying (asThreadsView . miMails . listList) (L.listReplace vec' Nothing)
              assign (asThreadsView . miMails . listLength) (Just (Exact (length vec')))
              assign (asThreadsView . miMarkedMails) 0 )
    }

setUnread :: Action 'ViewMail 'ScrollingMailView ()
setUnread =
    Action
    { _aDescription = ["toggle unread"]
    , _aAction = updateReadState AddTag
    }

-- | Chain action that will only run next action if the selected list
-- item is different after the first action
--
onListMove, (?>)
  :: forall v ctx a. HasList ctx
  => Action v ctx a
  -> Action v ctx ()
  -> Action v ctx ()
onListMove (Action moveDesc move) (Action nextDesc next) =
  Action (moveDesc <> nextDesc) $ do
    before <- use (list @ctx . L.listSelectedL)
    _ <- move
    after <- use (list @ctx . L.listSelectedL)
    when
      (before /= after) next
(?>) = onListMove

-- | /Special/ form of the chain combinator of `onListMove` that also
-- focuses the view of the next action
-- For example: listDown !?> displayMail means: move in the current
-- context, and only if it moved, perform the !*> focus transition and
-- run displayMail
--
(!?>)
  :: forall v v' ctx ctx' a.
     ( HasList ctx
     , Focusable v' ctx'
     , HasName ctx
     , HasViewName v
     , HasName ctx'
     , HasViewName v'
     , ViewTransition v v'
     )
  => Action v ctx a
  -> Action v' ctx' ()
  -> Action v ctx ()
move !?> next = move `onListMove` (noop !*> next)

listUp
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listUp = Action ["list up"] (modifying (list @ctx) L.listMoveUp)

listDown
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listDown = Action ["list down"] (modifying (list @ctx) L.listMoveDown)

listJumpToStart
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listJumpToStart = Action ["list top"] (modifying (list @ctx) (L.listMoveTo 0))

listJumpToEnd
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listJumpToEnd = Action ["list bottom"] (modifying (list @ctx) (L.listMoveTo (-1)))

-- | Check whether a mail composition is in progress.
hasActiveCompose :: Action v ctx Bool
hasActiveCompose =
    Action
    { _aDescription = ["return True if an active mail is composed"]
    , _aAction = uses (asCompose . cLifecycle) (== Active)
    }

-- | Update the AppState with a 'MIMEMessage'. The instance will have
-- the current selected 'MIMEMessage' encapsulated as an @inline@
-- message.
encapsulateMail :: Action 'ViewMail 'ScrollingMailView ()
encapsulateMail =
  Action
    { _aDescription = ["forward selected e-mail"]
    , _aAction = do
        mail <- use (asMailView . mvMail)
        case mail of
          Nothing -> showWarning "No mail selected for forwarding"
          Just m -> do
            charsets <- use (asConfig . confCharsets)
            let
              origSubj = views (headerSubject charsets) fold m
              origFrom = views (headerFrom charsets) AddressText.renderAddresses m
              newSubj = "[" <> origFrom <> ": " <> origSubj <> "]"
            modifying (asCompose . cAttachments)
              (L.listInsert 1 (encapsulate m) . L.listInsert 0 (createTextPlainMessage mempty))
            assign (asCompose . cIntent) Forward
            assign (asCompose . cLifecycle) Active
            modifying (asCompose . cSubject . editEditorL . E.editContentsL)
              (insertMany newSubj . clearZipper)
    }

-- | Update the 'AppState' with a quoted version of the currently
-- selected mail in order to reply to it.
--
senderReply, groupReply :: Action 'ViewMail 'ScrollingMailView Bool
senderReply = Action ["reply"] (mailReply ReplyToSender)
groupReply = Action ["group-reply"] (mailReply ReplyToGroup)

mailReply
  :: ReplyMode
  -> T.EventM Name AppState Bool
mailReply mode = do
  m <- preuse (asThreadsView .  miListOfMails . to L.listSelectedElement . _Just . _2 . _2)
  case m of
    Nothing -> showWarning "No mail selected" $> False
    Just _ -> do
      messageId <- use (asMailView . mvMailId)
      case messageId of
        Nothing -> showWarning "Inconsistent state: no reply messageId, but a mail was selected" $> False
        Just msgId -> do
          mail <- use (asMailView . mvMail)
          mbody <- use (asMailView . mvBody)
          replyWithMode mail mbody mode msgId


attachmentSenderReply, attachmentGroupReply :: Action 'ViewMail 'MailListOfAttachments Bool
attachmentSenderReply = Action ["reply to sender"] (attachmentReplyWithMode ReplyToSender)
attachmentGroupReply = Action ["reply to all"] (attachmentReplyWithMode ReplyToGroup)

attachmentReplyWithMode :: ReplyMode -> T.EventM Name AppState Bool
attachmentReplyWithMode mode =
      preuse (asThreadsView .  miListOfMails . to L.listSelectedElement . _Just . _2 . _2)
    >>= maybe
      (showWarning "No mail selected" $> False)
      (\_ -> do
         entity <- preuse (asMailView . mvAttachments . to L.listSelectedElement . _Just . _2)
         case entity of
          Nothing -> showWarning "No item selected" $> False
          Just attachment ->
            do
            charsets <- use (asConfig . confCharsets)
            textwidth <- use (asConfig . confMailView . mvTextWidth)
            s <- get
            runExceptT $ entityToDisplay attachment textwidth charsets (findAutoview s attachment)
            >>= either
              (\err -> showError err $> False)
              (\mbody -> do
                  msgId <- use (asMailView . mvMailId)
                  case msgId of
                    Nothing -> showWarning "Inconsistent state: no reply messageId, but a mail was selected" $> False
                    Just msgId' -> do
                      mail <- use (asMailView . mvMail)
                      replyWithMode mail mbody mode msgId'
              )
      )

replyWithMode
  :: Maybe MIMEMessage
  -> BodyPresentation
  -> ReplyMode
  -> B.ByteString
  -> T.EventM Name AppState Bool
replyWithMode mail mbody mode messageId = do
      charsets <- use (asConfig . confCharsets)
      case mail of
        Nothing -> do
          modifying (asViews . vsFocusedView) (Brick.focusSetCurrent Threads)
          showWarning "No mail selected for replying" $> False
        Just m -> do
          mailboxes <- use (asConfig . confComposeView . cvIdentities)
          let
            idents = case mailboxes of
              [] -> pure $ Mailbox Nothing (AddrSpec "CHANGE.ME" (DomainDotAtom $ "YOUR" :| ["DOMAIN"]))
              (x:xs) -> x :| xs
            settings = defaultReplySettings idents & set replyMode mode
          let
            quoted = toQuotedMail charsets settings mbody m
            setText l t = modifying (asCompose . l . editEditorL . E.editContentsL)
                                    (insertMany t . clearZipper)
          setText cTo (views (headerTo charsets) AddressText.renderAddresses quoted)
          setText cFrom (views (headerFrom charsets) AddressText.renderAddresses quoted)
          setText cSubject (views (headerSubject charsets) fold quoted)
          setText cCc (views (headerCC charsets) AddressText.renderAddresses quoted)
          assign (asCompose . cHeaders) $
            Headers []
              & set headerInReplyTo (view headerInReplyTo quoted)
              & set headerReferences (view headerReferences quoted)
          assign (asCompose . cLifecycle) Active
          modifying (asCompose . cAttachments) (insertOrReplaceAttachment quoted)
          modifying (asCompose . cIntent) (const $ Reply mode messageId)
          pure True

setCompositionActive :: Action v ctx ()
setCompositionActive = Action ["set mail composition lifecycle to active"] (assign (asCompose . cLifecycle) Active)

-- | Toggles whether we want to show all headers from an e-mail or a
-- filtered list in the 'AppState'.
--
toggleHeaders :: Action 'ViewMail 'ScrollingMailView ()
toggleHeaders = Action
  { _aDescription = ["toggle mail headers"]
  , _aAction = modifying (asMailView . mvHeadersState) f
  }
  where
    f Filtered = ShowAll
    f ShowAll = Filtered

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

-- | Selects the next unread mail in a thread.
--
selectNextUnread :: Action 'ViewMail 'ListOfMails ()
selectNextUnread = Action
  { _aDescription = ["select next unread"]
  , _aAction = do
      -- find by unread tag...
      p <- uses (asConfig . confNotmuch . nmNewTag) hasTag
      -- but if there is no resulting selection, move to the
      -- last element in the list
      let f l = maybe (L.listMoveTo (-1) l) (const l) (view L.listSelectedL l)
      modifying (asThreadsView . miListOfMails) (f . L.listFindBy (p . view _2))
  }

-- | Toggles or untoggles the selected item.
--
toggleListItem :: forall v ctx. HasToggleableList ctx => Action v ctx ()
toggleListItem =
    Action
    { _aDescription = ["toggle selected state of a list item"]
    , _aAction = toggle @ctx
    }

untoggleListItems :: forall v ctx. HasToggleableList ctx => Action v ctx ()
untoggleListItems =
    Action
    { _aDescription = ["untoggle all selected list items"]
    , _aAction = untoggleAll @ctx
    }

-- | Delete an attachment from a mail currently being composed.
--
-- TODO: could this be generalised over a type class?
-- (See https://github.com/purebred-mua/purebred/issues/366)
--
delete :: Action 'ComposeView 'ComposeListOfAttachments ()
delete =
    Action
    { _aDescription = ["delete entry"]
    , _aAction = do
        len <- uses (asCompose . cAttachments . L.listElementsL) length
        if len < 2
          then
            showWarning "You may not remove the only attachment"
          else
            use (asCompose . cAttachments . L.listSelectedL)
            >>= modifying (asCompose . cAttachments) . maybe id L.listRemove
    }

-- | Adds all selected files as attachments to the e-mail.
--
createAttachments :: Action 'FileBrowser 'ListOfFiles ()
createAttachments = Action ["adds selected files as attachments"] $ do
  sel <- uses (asFileBrowser . fbEntries) FB.fileBrowserCursor
  if isFileUnderCursor sel then
    put =<< liftIO . makeAttachmentsFromSelected =<< get
    else view aAction fileBrowserToggleFile

-- | Action to deal with a choice from the confirmation dialog.
--
handleConfirm :: Action 'ComposeView 'ConfirmDialog Bool
handleConfirm = Action ["handle confirmation"] keepOrDiscardDraft

-- | Edit an e-mail as a new mail. This is typically used by saving a
-- mail under composition for later and continuing the draft. Another
-- use case can be editing an already sent mail in order to send it to
-- anther recipient.
--
composeAsNew :: Action 'ViewMail 'ScrollingMailView Bool
composeAsNew = Action ["edit mail as new"] $ do
  msgId <- use (asMailView . mvMailId)
  case msgId of
    Nothing -> showWarning "No displayed mail ID for editing" $> False
    Just displayedId -> do
      mail <- preuse
        (asThreadsView . miListOfMails . L.listElementsL . traversed . _2
          . filtered ((== displayedId) . view mailId))
      case mail of
        Nothing -> showWarning "Displayed mail is not in the current thread" $> False
        Just displayedMail -> do
          pmail <- use (asMailView . mvMail)
          case pmail of
            Nothing -> showWarning "No mail displayed for editing" $> False
            Just _ -> do
              charsets <- use (asConfig . confCharsets)
              runExceptT (do
                compose <- liftEither $ newComposeFromMail charsets pmail
                specialCaseForDraft displayedMail
                pure compose)
                >>= \case
                  Left err -> showError err $> False
                  Right c -> assign asCompose c $> True

-- | This is a special case workaround for draft mails used by
-- 'composeAsNew'. If the mail we're handling is a draft mail, remove
-- the draft on the file system, otherwise do nothing. That will
-- result in creating a copy mail object for non-draft mails.
--
specialCaseForDraft ::
     (MonadState AppState m, MonadIO m, MonadError Error m)
  => NotmuchMail
  -> m ()
specialCaseForDraft mail = do
  server <- use storageServer
  draftTag <- use (asConfig . confNotmuch . nmDraftTag)
  when (draftTag `elem` view mailTags mail)
    $ Purebred.Storage.Client.mailFilepath mail server
      >>= flip Purebred.Storage.Client.unindexFilePath server


fileBrowserToggleFile :: Action 'FileBrowser 'ListOfFiles ()
fileBrowserToggleFile =
  Action ["toggle file browser file"] $
    T.zoom (asFileBrowser . fbEntries) FB.maybeSelectCurrentEntry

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


fromAddressBookDescription :: T.Text
fromAddressBookDescription = "fill in addresses from address book"

fromAddressBook :: Action 'ComposeView 'ComposeTo ()
fromAddressBook = Action [fromAddressBookDescription] fromAddressBookForTo

fromAddressBookCC :: Action 'ComposeView 'ComposeCc ()
fromAddressBookCC = Action [fromAddressBookDescription] (
  do
    line <- uses (asCompose . cCc . editEditorL . E.editContentsL) currentLine
    runExceptT (retrieveAddresses line)
        >>= either
        showError
        ( \addr ->
            modifying
                (asCompose . cCc . editEditorL . E.editContentsL)
                ( insertMany (AddressText.renderAddresses addr) . clearZipper
                )
        )
                                                            )
fromAddressBookBCC :: Action 'ComposeView 'ComposeBcc ()
fromAddressBookBCC = Action [fromAddressBookDescription] (
  do
    line <- uses (asCompose . cBcc . editEditorL . E.editContentsL) currentLine
    runExceptT (retrieveAddresses line)
        >>= either
        showError
        ( \addr ->
            modifying
                (asCompose . cBcc . editEditorL . E.editContentsL)
                ( insertMany (AddressText.renderAddresses addr) . clearZipper
                )
        )
  )

fromAddressBookThreads :: Action 'Threads 'ComposeTo ()
fromAddressBookThreads = Action [fromAddressBookDescription] fromAddressBookForTo

fromAddressBookMail :: Action 'ViewMail 'ComposeTo ()
fromAddressBookMail = Action [fromAddressBookDescription] fromAddressBookForTo

undo :: Action v ctx ()
undo = Action
  ["undo last tagging operation"]
  (popApply (asUndoStack . usUndo) (asUndoStack . usRedo) runReverse "undo")

redo :: Action v ctx ()
redo = Action
  ["redo last tagging operation"]
  (popApply (asUndoStack . usRedo) (asUndoStack . usUndo) runForward "redo")

-- Function definitions for actions
--

-- | Traverse and make attachments from the selected files in the file
-- browser.
makeAttachmentsFromSelected :: AppState -> IO AppState
makeAttachmentsFromSelected s = do
  let toggled = view FB.fileInfoFilePathL
                <$> view (asFileBrowser . fbEntries . to FB.fileBrowserSelection) s
      selected = view FB.fileInfoFilePathL
                 <$> toListOf (asFileBrowser . fbEntries . to FB.fileBrowserCursor . traversed) s
  parts <- traverse (\x -> createAttachmentFromFile (mimeType x) x) (toggled `union` selected)
  pure $ s & over (asCompose . cAttachments) (listAppendAttachments parts)
    . over (asViews . vsFocusedView) (Brick.focusSetCurrent ComposeView)
    . set (asViews . vsViews . ix ComposeView . vFocus) ComposeListOfAttachments
  where
    listAppendAttachments parts = L.listMoveTo (-1) . over L.listElementsL (<> Vector.fromList parts)


-- | Determine if the selected directory entry is a file or not. We do
-- not support adding entire directories to the e-mail.
--
isFileUnderCursor :: Maybe FB.FileInfo -> Bool
isFileUnderCursor = maybe False (FB.fileTypeMatch [FB.RegularFile])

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

-- | Operate over either toggled or a single selected list item
--
toggledOrSelectedItemHelper
  :: forall n m b.
     (HasToggleableList n, MonadState AppState m)
  => ([Inner n] -> m b)
  -> (Inner n -> Inner n)
  -> m ()
toggledOrSelectedItemHelper fx updateFx = do
  toggled   <- gets (toListOf (toggledItemsL @n))
  selected  <- gets (toListOf (list @n . L.listSelectedElementL . inner @n))
  if null toggled
    then fx selected >> modifying (list @n . L.listSelectedElementL . inner @n) updateFx
    else fx toggled >> modifying (toggledItemsL @n) updateFx
  pure ()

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

-- | Retrieve the given tag operations from the given editor widget
-- and parse them.
--
getEditorTagOps :: forall n. (HasEditor n) => AppState -> Either UserMessage [TagOp]
getEditorTagOps s =
  let contents = (foldr (<>) "" $ E.getEditContents $ view (editorL @n) s)
  in parseTagOps contents

updateStateWithParsedMail :: T.EventM Name AppState ()
updateStateWithParsedMail = do
  server <- use storageServer
  charsets <- use (asConfig . confCharsets)
  textwidth <- use (asConfig . confMailView . mvTextWidth)
  preferredContentType <- use (asConfig . confMailView . mvPreferredContentType)
  s <- get
  selectedItemHelper (asThreadsView . miListOfMails) $ \(_, m) ->
    runExceptT (parseMail m server >>= bodyToDisplay s textwidth charsets preferredContentType)
    >>= either
      (\e -> do
        showError e
        modifying (asViews . vsFocusedView) (Brick.focusSetCurrent Threads) )
      (\(pmail, mbody) -> do
         assign (asMailView . mvMail) (Just pmail)
         assign (asMailView . mvBody) mbody
         assign (asMailView . mvMatchInfo) NoSearch
         assign (asMailView . mvSearchIndex) 0
         assign (asMailView . mvMailId) (Just $ view mailId m)
         Brick.invalidateCacheEntry ScrollingMailView
         modifying (asViews . vsFocusedView) (Brick.focusSetCurrent ViewMail)
         assign (asMailView . mvAttachments) (setEntities pmail) )
  where
    setEntities m =
      L.list MailListOfAttachments (view vector $ toListOf entities m) 0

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

-- | Build the MIMEMessage, sanitize filepaths, serialize and send it
--
sendMail :: (MonadState AppState m, MonadCatch m, MonadIO m) => m Bool
sendMail = do
  charsets <- use (asConfig . confCharsets)
  result <- gets (validateComposeFields . extractRawHeaders)
  replytype <- preuse (asCompose . cIntent . iReply . _2)
  case result of
    Left msg -> showUserMessage msg $> False
    Right hdrs -> do
      let mailbuilder m = m
                & set (headerFrom charsets) (Single <$> view vhFrom hdrs)
                & set (headerTo charsets) (view vhTo hdrs)
                & set (headerCC charsets) (view vhCc hdrs)
                & set (headerBCC charsets) (view vhBcc hdrs)
      buildMail (view vhSubject hdrs) mailbuilder $ \bs -> do
        r <- runExceptT (trySendAndCatch bs)
        case r of
          Left err -> showError err $> False
          Right _ -> do
            archiveSentMail bs
            tagRepliedMail replytype
            pure True

tagRepliedMail
  :: (MonadState AppState m, MonadIO m)
  => Maybe B.ByteString
  -> m ()
tagRepliedMail replytype = do
  server <- use storageServer
  repliedTag <- use (asConfig . confNotmuch . nmRepliedTag)
  case replytype of
      Nothing -> pure ()
      Just messageId -> do
        tagResult <- runExceptT $
          Purebred.Storage.Client.messageTagModifyById [AddTag repliedTag] messageId server
          >>= \changes -> recordTagChanges [changes] *> reconcileTags [view _2 changes]
        either showError pure tagResult

archiveSentMail :: (MonadState AppState m, MonadIO m) => B.Builder -> m ()
archiveSentMail builder = do
  server <- use storageServer
  maildir <- use (asConfig . confNotmuch . nmDatabase)
  sentTag <- use (asConfig . confNotmuch . nmSentTag)
  r <- runExceptT(do
            fp <- createSentFilePath maildir
            tryIO $ LB.writeFile fp (B.toLazyByteString builder)
            Purebred.Storage.Client.indexFilePath fp [sentTag] server
            )
  either showError pure r

extractRawHeaders :: AppState -> RawHeaders
extractRawHeaders s =
  RawHeaders
    { _rhFrom = view (asCompose . cFrom . editEditorL . E.editContentsL . to currentLine) s,
      _rhTo = view (asCompose . cTo . editEditorL . E.editContentsL . to currentLine) s,
      _rhCc = view (asCompose . cCc . editEditorL . E.editContentsL . to currentLine) s,
      _rhBcc = view (asCompose . cBcc . editEditorL . E.editContentsL . to currentLine) s,
      _rhSubject = view (asCompose . cSubject . editEditorL . E.editContentsL . to currentLine) s
    }

validateComposeFields ::
  RawHeaders ->
  Either UserMessage ValidatedHeaders
validateComposeFields raw = do
  from <- parseField ComposeFrom parseMailboxList (view rhFrom raw)
  when (null from) $
    Left (makeWarning ComposeFrom "From must contain at least one mailbox")
  to' <- parseField ComposeTo parseAddressList (view rhTo raw)
  cc <- parseField ComposeCc parseAddressList (view rhCc raw)
  bcc <- parseField ComposeBcc parseAddressList (view rhBcc raw)
  let subject = view rhSubject raw
      hasRecipient (Single _) = True
      hasRecipient (Group _ mailboxes) = not (null mailboxes)
  if any hasRecipient (to' <> cc <> bcc)
    then pure $ ValidatedHeaders from to' cc bcc subject
    else Left $ makeWarning ComposeTo "At least one recipient is required"
  where
    parseField
      :: Name
      -> (T.Text -> Either String a)
      -> T.Text
      -> Either UserMessage a
    parseField widget parser =
      first (makeWarning widget . T.pack) . parser

-- | Build a mail with common headers, sanitize it, run pre-send hooks and
-- serialize it before executing the continuation.
buildMail
  :: (MonadState AppState m, MonadIO m)
  => T.Text
  -> (MIMEMessage -> MIMEMessage)
  -> (B.Builder -> m a)
  -> m a
buildMail subject mailbuilder k = do
  charsets <- use (asConfig . confCharsets)
  now <- liftIO getZonedTime
  attachments' <- uses (asCompose . cAttachments . L.listElementsL) toList
  cHdrs <- use (asCompose . cHeaders)
  mail <- case attachments' of
    [x] -> pure x
    x:xs -> do
      boundary <- getStdRandom uniform
      pure $ createMultipartMixedMessage boundary (x :| xs)
    [] ->
      -- Shouldn't happen (user should be prevented from deleting the
      -- last attachment).  If it does happen, send an empty body.
      pure $ createTextPlainMessage mempty

  let referencesHdr = view headerReferences cHdrs
      replyToHdr = view headerInReplyTo cHdrs
      m = mailbuilder mail
        & set (headerSubject charsets) (Just subject)
        & set headerDate (Just now)
        & set headerInReplyTo replyToHdr
        & set headerReferences referencesHdr
        & sanitizeMail charsets
  -- run pre-send hooks
  hooks <- uses (asConfig . confPlugins) (fmap (getPreSendHook . view preSendHook))
  m' <- use asConfig >>= runReaderT (foldr (>=>) pure hooks m)
  k (buildMessage m')

-- | Send the mail, but catch and show an error if it happened.
trySendAndCatch
  :: (MonadState AppState m, MonadIO m, MonadCatch m, MonadError Error m)
  => B.Builder -> m ()
trySendAndCatch m = do
  cmd <- use (asConfig . confComposeView . cvSendMailCmd)
  defMailboxes <- use (asConfig . confComposeView . cvIdentities)
  (liftIO (cmd m) >>= either throwError (const $ assign asCompose (initialCompose defMailboxes)))
    `catch` (throwError . SendMailError . (show :: IOException -> String))

-- | santize the mail before we send it out
-- Note: currently only strips away path names from files
sanitizeMail :: CharsetLookup -> MIMEMessage -> MIMEMessage
sanitizeMail charsets =
  over (attachments . headers . contentDisposition . traversed . filename charsets) takeFileName

initialCompose :: [Mailbox] -> Compose
initialCompose mailboxes =
  Compose
    (statefulEditor $ E.editorText ComposeFrom (Just 1) (AddressText.renderMailboxes mailboxes))
    (statefulEditor $ E.editorText ComposeTo (Just 1) "")
    (statefulEditor $ E.editorText ComposeCc (Just 1) "")
    (statefulEditor $ E.editorText ComposeBcc (Just 1) "")
    (statefulEditor $ E.editorText ComposeSubject (Just 1) "")
    (L.list ComposeListOfAttachments mempty 1)
    initialDraftConfirmDialog
    NewMail
    Idle
    (Headers [])

-- | Set the compose state from an existing mail. This is typically
-- used for re-editing draft mails.
newComposeFromMail :: CharsetLookup -> Maybe MIMEMessage -> Either Error Compose
newComposeFromMail charsets m =
  let subject = preview (_Just . headerSubject charsets . _Just) m
      decodeAddressNames
        :: CharsetLookup
        -> [Address]
        -> [Address]
      decodeAddressNames c = map decodeAddress
        where
            decodeName = decodeEncodedWords c . T.encodeUtf8
            decodeMailbox (Mailbox n addrSpec) =
              Mailbox (decodeName <$> n) addrSpec
            decodeAddress (Single mbx) = Single (decodeMailbox mbx)
            decodeAddress (Group n mailboxes) =
              Group (decodeName n) (map decodeMailbox mailboxes)
      addressHeader
        :: CI B.ByteString
        -> (T.Text -> Either String [Address])
        -> T.Text
      addressHeader n parser =
        let raw = fromMaybe "" $ preview (_Just . headers . at n . _Just . to (T.decodeUtf8With lenientDecode)) m
         in case parser raw of
              -- fields are fully parsable, but we'll have to return
              -- encoded names back to avoid rendering something like
              -- =?utf-8?Q?Do in front of a mailbox
              (Right addresses) -> AddressText.renderAddresses $ decodeAddressNames charsets addresses
              _ -> raw
      from = addressHeader "from" (fmap (map Single) . parseMailboxList)
      to' = addressHeader "to" parseAddressList
      cc = addressHeader "cc" parseAddressList
      bcc = addressHeader "bcc" parseAddressList
      orEmpty = view (non "")
   in do
    attachments' <- traverse (toMIMEMessage charsets) (toListOf (_Just . entities) m)
    pure $ Compose
        (statefulEditor $ E.editorText ComposeFrom (Just 1) from)
        (statefulEditor $ E.editorText ComposeTo (Just 1) to')
        (statefulEditor $ E.editorText ComposeCc (Just 1) cc)
        (statefulEditor $ E.editorText ComposeBcc (Just 1) bcc)
        (statefulEditor $ E.editorText ComposeSubject (Just 1) (orEmpty subject))
        (L.list ComposeListOfAttachments (view vector attachments') 1)
        initialDraftConfirmDialog
        NewMail
        Active
        (Headers []
          & set headerInReplyTo (maybe [] (view headerInReplyTo) m)
          & set headerReferences (maybe [] (view headerReferences) m))

initialDraftConfirmDialog :: Dialog ConfirmDraft Name
initialDraftConfirmDialog = dialog
  (Just (Brick.txt "Keep draft?"))
  (Just (ButtonKeep, [("Keep", ButtonKeep, Keep), ("Discard", ButtonDiscard, Discard)]))
  50

-- | Serialise the WireEntity and write it to a temporary file. If no WireEntity
-- exists (e.g. composing a new mail) just use the empty file. When the
-- serialising fails, we return an error. Once the editor exits, read the
-- contents from the temporary file, delete it and create a MIME message out of
-- it. Set it in the Appstate.
invokeEditor' ::
     (MonadError Error m, MonadIO m, MonadState AppState m, MonadMask m)
  => m T.Text
invokeEditor' = do
  maildir <- use (asConfig . confNotmuch . nmDatabase)
  cmd <- use (asConfig . confEditor)
  maybeEntity <- preuse (asCompose . cAttachments . to L.listSelectedElement . _Just . _2 . to getTextPlainPart . _Just)
  let
    mkEntity :: (MonadError Error m) => m B.ByteString
    mkEntity = maybe (pure mempty) entityToBytes maybeEntity
    entityCmd = EntityCommand handleExitCodeTempfileContents
      (draftFileResoure maildir) (\_ fp -> proc cmd [fp]) tryReadProcessStderr
  fmap outputToText . runEntityCommand . entityCmd =<< mkEntity

-- | Launch an attachment viewer asynchronously, using the handler's
-- temporary-file policy. Completion and errors are reported to the UI.
openCommand' :: MailcapHandler -> T.EventM Name AppState ()
openCommand' cmd =
  selectedItemHelper (asMailView . mvAttachments) $ \ent -> do
    hide ViewMail 0 MailAttachmentOpenWithEditor
    switchMode' ViewMail MailListOfAttachments
    chan <- use bChan
    modifying (asAsync . aAttachmentGeneration) nextGeneration
    gen <- use (asAsync . aAttachmentGeneration)
    worker <- liftIO $ Async.async $ do
      result <- runExceptT (void $ go ent)
      writeBChan chan (AttachmentProcessFinished gen result)
    assign (asAsync . aAttachmentProcess) (Just worker)
  where
    go ent = do
      bytes <- entityToBytes ent
      let entCmd = mailcapHandlerToEntityCommand cmd bytes
                   & set ccRunProcess tryReadProcessStderrManaged
      runEntityCommand entCmd

-- | Pass the serialized WireEntity to a Bytestring as STDIN to the process. No
-- temporary file is used. If either no WireEntity exists (e.g. none selected)
-- or it can not be serialised an error is returned.
pipeCommand' :: (MonadIO m, MonadMask m, MonadState AppState m) => FilePath -> m ()
pipeCommand' cmd
  | null cmd = showWarning "Empty command"
  | otherwise = do
      let
        go ent = do
          bytes <- entityToBytes ent
          let
            entCmd = EntityCommand
              handleExitCodeThrow
              emptyResource
              (\b _ -> setStdin (byteStringInput $ LB.fromStrict b) (proc cmd []))
              tryReadProcessStderr
              bytes
          outputToText <$> runEntityCommand entCmd
      selectedItemHelper (asMailView . mvAttachments) $ \ent ->
        runExceptT (go ent) >>= either showError (const $ pure ())


editAttachment ::
     (MonadState AppState m, MonadIO m, MonadMask m) => ViewName -> Name -> m ()
editAttachment n w =
  selectedItemHelper (asCompose . cAttachments) $ \m ->
    case preview (headers . contentDisposition . folded . dispositionType) m of
      Just Inline ->
        let updatePart t =
              modifying
                (asCompose . cAttachments)
                (\list' -> case L.listSelectedElement list' of
                    Nothing -> L.listInsert 0 (createTextPlainMessage t) list'
                    Just _ -> L.listModify (setTextPlainBody t) list')
            errormsg e =
              ProcessError $
              "Editor exited abnormally ( " <>
              show e <> " ). Press Esc to continue."
         in runExceptT invokeEditor' >>=
            either (\e -> showError (errormsg e) *> switchMode' n w) updatePart
      _ -> showWarning "Not yet implemented. See #182"

-- | Insert or replace a fully prepared reply
--
insertOrReplaceAttachment ::
  MIMEMessage
  -> L.List Name MIMEMessage
  -> L.List Name MIMEMessage
insertOrReplaceAttachment newPart l =
  case L.listSelectedElement l of
    Nothing -> L.listInsert 0 newPart l
    Just _ ->
        -- replace
        L.listModify (const newPart) l

getTextPlainPart :: MIMEMessage -> Maybe WireEntity
getTextPlainPart = firstOf (entities . filtered f)
  where
  f = matchContentType "text" (Just "plain") . view (headers . contentType)

mimeType :: FilePath -> ContentType
mimeType =
  fromRight contentTypeApplicationOctetStream
  . parseOnly parseContentType . defaultMimeLookup . T.pack

manageThreadTags ::
     (Traversable t, MonadIO m, MonadState AppState m)
  => [TagOp]
  -> t NotmuchThread
  -> m ()
manageThreadTags ops ts = do
  applyThreadTagOpsWithUndo ops ts >>= either showError pure

keepOrDiscardDraft :: (MonadIO m, MonadState AppState m) => m Bool
keepOrDiscardDraft = do
  r <- use (asCompose . cKeepDraft . to dialogSelection)
  case fmap snd r of
    Just Keep -> keepDraft
      >>= \case
      Left err -> showError err *> pure False
      Right _ -> showInfo "Draft saved" *> modify clearMailComposition *> pure True
    _anyOtherFailures -> do
      showInfo "Draft discarded"
      modify clearMailComposition
      pure True

keepDraft :: (MonadState AppState m, MonadIO m) => m (Either Error ())
keepDraft = do
  charsets <- use (asConfig . confCharsets)
  s <- get
  let hdrs = extractRawHeaders s
  let
    setHeaderWithFallback
      :: T.Text
      -> (T.Text -> Either String a)
      -> ASetter' MIMEMessage a
      -> ASetter' MIMEMessage (Maybe B.ByteString)
      -> MIMEMessage
      -> MIMEMessage
    setHeaderWithFallback rawText parser headerSetter setter =
        case parser rawText of
          Right addrs -> set headerSetter addrs
          Left _ -> set setter (Just $ T.encodeUtf8 rawText)
    mailbuilder m = m
                & setHeaderWithFallback (view rhFrom hdrs)
                (fmap (map Single) . parseMailboxList) (headerFrom charsets) (headers . at "from")
                & setHeaderWithFallback (view rhTo hdrs)
                parseAddressList (headerTo charsets) (headers . at "to")
                & setHeaderWithFallback (view rhCc hdrs)
                parseAddressList (headerCC charsets) (headers . at "cc")
                & setHeaderWithFallback (view rhBcc hdrs)
                parseAddressList (headerBCC charsets) (headers . at "bcc")
  buildMail (view rhSubject hdrs) mailbuilder $ \bs -> do
    server <- use storageServer
    maildir <- use (asConfig . confNotmuch . nmDatabase)
    draftTag <- use (asConfig . confNotmuch . nmDraftTag)
    runExceptT ( do
        fp <- createDraftFilePath maildir
        tryIO $ LB.writeFile fp (B.toLazyByteString bs)
        Purebred.Storage.Client.indexFilePath fp [draftTag] server )

-- | Clear substring-search dialog and reset search result
--
resetMatchingWords :: T.EventM Name AppState ()
resetMatchingWords = do
  -- clear search dialog unconditionally
  modifying (asMailView . mvFindWordEditor . E.editContentsL) clearZipper

  -- reset MailView fields and dump render cache, but only
  -- if there previously was a non-empty search result
  oldMatchInfo <- use (asMailView . mvMatchInfo)
  case oldMatchInfo of
    MatchCount n | n > 0 -> do
      oldBody <- use (asMailView . mvBody)
      let (matchInfo, newBody) = substringSearch oldBody ""
      assign (asMailView . mvBody) newBody
      assign (asMailView . mvMatchInfo) matchInfo
      assign (asMailView . mvSearchIndex) 0
      Brick.invalidateCacheEntry ScrollingMailView
    _ -> pure ()


fileBrowserSetWorkingDirectory ::
     (MonadState AppState m, MonadIO m) => m ()
fileBrowserSetWorkingDirectory = do
  modifying (asFileBrowser . fbSearchPath . editEditorL) (E.applyEdit gotoEOL)
  path <- uses (asFileBrowser . fbSearchPath . editEditorL . E.editContentsL) currentLine
  pathExists <- liftIO $ doesPathExist path
  if pathExists
    then do
      fb <- use (asFileBrowser . fbEntries) >>= liftIO . FB.setWorkingDirectory path
      modifying (asFileBrowser . fbSearchPath . editEditorL . E.editContentsL) (insertMany path . clearZipper)
      modifying (asFileBrowser . fbSearchPath) saveEditorState
      assign (asFileBrowser . fbEntries) fb
    else showWarning (T.pack $ path <> " does not exist")

switchMode' :: (MonadIO m, MonadState AppState m) => ViewName -> Name -> m ()
switchMode' vn w = do
  sink <- use logSink
  liftIO . sink . LT.pack $
    "focus on " <> show vn <> "/" <> show w
  modifying (asViews . vsFocusedView) (Brick.focusSetCurrent vn)
  assign (asViews . vsViews . at vn . _Just . vFocus) w

-- Parse the addresses out, grab the last bit of the input to use as a
-- needle to expand and return all addresses again to render into the
-- input line.
retrieveAddresses :: (MonadError Error m, MonadIO m, MonadState AppState m) => T.Text -> m [Address]
retrieveAddresses line = do
  addressBooks <- use (asConfig . confAddressBook)
  result <- queryAddresses (lastAddressFromLine line) addressBooks
  let addresses = AT.parseOnly AddressText.addressList line
  case addresses of
    -- If the line doesn't contain any existing addresses or garbage,
    -- return our address lookup result
    Left _ -> pure result
    Right addrs -> pure $ addrs <> result
  where
    lastAddressFromLine = T.strip . fromMaybe "" . safeLast . T.splitOn ","

-- retrieves and sets addresses in the To: field
fromAddressBookForTo :: T.EventM Name AppState ()
fromAddressBookForTo = do
  line <- uses (asCompose . cTo . editEditorL . E.editContentsL) currentLine
  runExceptT (retrieveAddresses line)
    >>= either
      showError
      ( \addr ->
          modifying
            (asCompose . cTo . editEditorL . E.editContentsL)
            ( insertMany (AddressText.renderAddresses addr) . clearZipper
            )
      )
