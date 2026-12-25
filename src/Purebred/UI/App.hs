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
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.App
  ( theApp
  , initialState
  , initialViews
  ) where

import Control.Lens (assign, modifying, use, view)
import Control.Monad (when)
import Control.Monad.State (get, gets, execStateT)
import Control.Monad.IO.Class (liftIO)
import qualified Control.Concurrent.Async as Async
import Data.Maybe (isJust)
import qualified Data.Map as Map
import qualified Data.Text.Lazy as T
import Data.Time.Clock (UTCTime(..))
import Data.Time.Calendar (fromGregorian)
import Data.Proxy
import qualified Data.Text
-- Haskeline integrations are imported through Brick.Haskeline.

import Brick
  ( App(..), BrickEvent(..), EventM, Widget
  , emptyWidget, showFirstCursor, vBox, vLimit, txt, padAll
  , getContext, availHeight, imageL
  )
import Brick.BChan (BChan)
import Brick.Focus (focusRing)
import qualified Brick.Types as T
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Brick.Widgets.FileBrowser as FB
import Brick.Widgets.Dialog (dialog, renderDialog)
import qualified Brick.Main as M
import qualified Graphics.Vty.Input.Events as Vty
import Graphics.Vty.Image (imageHeight)

import Purebred.Storage.Server
import Purebred.Types
import Purebred.Types.Presentation (MatchInfo(NoSearch), emptyBodyPresentation)
import Purebred.UI.Keybindings
import Purebred.UI.Index.Main
import Purebred.UI.Actions (runSearch, initialCompose, openSubmittedCommand)
import Purebred.UI.FileBrowser.Main
       (renderFileBrowser, renderFileBrowserSearchPathEditor)
import Purebred.UI.Mail.Main (renderAttachmentsList, renderMailView)
import Purebred.UI.Help.Main (renderHelp)
import Purebred.UI.About (renderAbout, handleAboutEvent)
import Purebred.UI.Status.Main (statusbar)
import Purebred.UI.Views
       (indexView, mailView, composeView, helpView,
        filebrowserView, focusedViewWidget, visibleViewWidgets,
        focusedViewName)
import Purebred.UI.ComposeEditor.Main (attachmentsEditor, drawHeaders, renderConfirm)
import Purebred.UI.Draw.Main (renderEditorWithLabel, renderHaskeline)
import Purebred.UI.Widgets (statefulEditor)
import Purebred.UI.Notifications (showError)
import qualified Brick.Haskeline as HB

-- * Synopsis
--
-- $synopsis
-- This module ties in all functions for rendering and handling events.
--

-- ** Differences to Brick
-- $differences
-- Purebred uses Brick widgets, but in order to make Purebred
-- configurable, we've made changes to how we use Brick. The single
-- difference to Brick is found on how we process keys (see
-- 'Purebred.UI.Keybindings'). Brick handles keys directly in the
-- widget. Purebred instead looks up keybindings first. If nothing
-- matches, the key is forwarded to the widget.

-- | Main UI drawing function. Looks up which widgets need to be
-- rendered in the current 'View' and traverses each layer pattern
-- matching the 'ViewName' and widget 'Name' in 'renderWidget' to draw
-- the widget.
--
drawUI :: AppState -> [Widget Name]
drawUI s =
  let layers = renderLayer s <$> visibleViewWidgets s
      viewerDialog = dialog
        (Just (txt "Attachment viewer"))
        (Just (ButtonCloseAttachment, [("Close viewer", ButtonCloseAttachment, ())]))
        60
  in if isJust (view (asAsync . aAttachmentProcess) s)
     then renderDialog viewerDialog
       (padAll 1 (vBox
         [ txt "An external attachment viewer is running."
         , txt "Enter or Esc: close viewer and return to Purebred."
         , txt "For terminal viewers, use Pipe to instead."
         ])) : layers
     else if view asAboutVisible s
          then renderAbout : layers
          else layers

renderLayer :: AppState -> [Name] -> Widget Name
renderLayer s names
  | focusedViewName s == ViewMail
  , focusedViewWidget s `elem` [ScrollingMailView, ScrollingMailViewFindWordEditor]
  , ScrollingMailView `elem` names = T.Widget (T.hSize layer) (T.vSize layer) $ do
      fixed <- traverse renderFixed names
      context <- getContext
      let fixedHeight = sum [imageHeight (view imageL r) | Just r <- fixed]
      body <- T.render $ vLimit (max 0 (availHeight context - fixedHeight)) (widget ScrollingMailView)
      -- Brick draws fixed widgets first. Redraw the status bar after the
      -- viewport so progress reflects this frame's scrolling and dimensions.
      let reuse StatusBar _ = widget StatusBar
          reuse n result = (widget n) { T.render = pure (maybe body id result) }
      T.render $ vBox $ zipWith reuse names fixed
  | otherwise = layer
  where
    widget = renderWidget s (focusedViewName s)
    layer = vBox (widget <$> names)
    renderFixed ScrollingMailView = pure Nothing
    renderFixed n = Just <$> T.render (widget n)

renderWidget :: AppState -> ViewName -> Name -> Widget Name
renderWidget s _ ListOfThreads = renderListOfThreads s
renderWidget s ViewMail ListOfMails = vLimit (view (asConfig . confMailView . mvIndexRows) s) (renderListOfMails s)
renderWidget s _ MailAttachmentOpenWithEditor =
  renderHaskeline (Proxy @'MailAttachmentOpenWithEditor) "Open with:" (view (asMailView . mvOpenCommand) s) s
renderWidget s _ MailAttachmentPipeToEditor =
  renderEditorWithLabel (Proxy @'MailAttachmentPipeToEditor) "Pipe to:" s
renderWidget s _ ListOfMails = renderListOfMails s
renderWidget s _ ComposeListOfAttachments = attachmentsEditor s
renderWidget s _ MailListOfAttachments = renderAttachmentsList s
renderWidget s _ ListOfFiles = renderFileBrowser s
renderWidget s _ ManageFileBrowserSearchPath = renderFileBrowserSearchPathEditor s
renderWidget s _ SaveToDiskPathEditor =
  renderEditorWithLabel (Proxy @'SaveToDiskPathEditor) "Save to file:" s
renderWidget s _ SearchThreadsEditor =
  renderHaskeline (Proxy @'SearchThreadsEditor) "Query:" (view (asThreadsView . miSearchThreadsEditor) s) s
renderWidget s _ ManageMailTagsEditor =
  renderEditorWithLabel (Proxy @'ManageMailTagsEditor) "Labels:" s
renderWidget s _ ManageThreadTagsEditor =
  renderEditorWithLabel (Proxy @'ManageThreadTagsEditor) "Labels:" s
renderWidget s _ ScrollingMailView = renderMailView s
renderWidget s _ ScrollingMailViewFindWordEditor =
  renderEditorWithLabel (Proxy @'ScrollingMailViewFindWordEditor) "Search for:" s
renderWidget s _ ScrollingHelpView = renderHelp s
renderWidget s _ ComposeFrom = renderEditorWithLabel (Proxy @'ComposeFrom) "From:" s
renderWidget s _ ComposeTo = renderEditorWithLabel (Proxy @'ComposeTo) "To:" s
renderWidget s _ ComposeCc = renderEditorWithLabel (Proxy @'ComposeCc) "Cc:" s
renderWidget s _ ComposeBcc = renderEditorWithLabel (Proxy @'ComposeBcc) "Bcc:" s
renderWidget s _ ComposeSubject = renderEditorWithLabel (Proxy @'ComposeSubject) "Subject:" s
renderWidget s _ ComposeHeaders = drawHeaders s
renderWidget s _ StatusBar = statusbar s
renderWidget s _ ConfirmDialog = renderConfirm s
renderWidget _ _ _ =
  -- this case handles symbolic Names that don't represent a
  -- top-level widget (e.g. dialog buttons)
  emptyWidget

-- | Main event handler
--
handleViewEvent :: ViewName -> Name -> Vty.Event -> EventM Name AppState ()
handleViewEvent = f where
  f ComposeView ComposeFrom = dispatch eventHandlerComposeFrom
  f ComposeView ComposeSubject = dispatch eventHandlerComposeSubject
  f ComposeView ComposeTo = dispatch eventHandlerComposeTo
  f ComposeView ComposeCc = dispatch eventHandlerComposeCc
  f ComposeView ComposeBcc = dispatch eventHandlerComposeBcc
  f ComposeView ComposeListOfAttachments = dispatch eventHandlerComposeListOfAttachments
  f Threads ComposeFrom =  dispatch eventHandlerThreadComposeFrom
  f Threads ComposeSubject = dispatch eventHandlerThreadComposeSubject
  f Threads ComposeTo = dispatch eventHandlerThreadComposeTo
  f Threads ListOfThreads = dispatch eventHandlerListOfThreads
  f Threads ManageThreadTagsEditor = dispatch eventHandlerManageThreadTagsEditor
  f Threads SearchThreadsEditor = dispatch eventHandlerSearchThreadsEditor
  f ViewMail ManageMailTagsEditor = dispatch eventHandlerViewMailManageMailTagsEditor
  f ViewMail MailListOfAttachments = dispatch eventHandlerMailsListOfAttachments
  f ViewMail MailAttachmentOpenWithEditor = dispatch eventHandlerMailAttachmentOpenWithEditor
  f ViewMail MailAttachmentPipeToEditor = dispatch eventHandlerMailAttachmentPipeToEditor
  f ViewMail ScrollingMailViewFindWordEditor = dispatch eventHandlerScrollingMailViewFind
  f ViewMail SaveToDiskPathEditor = dispatch eventHandlerSaveToDiskEditor
  f ViewMail ComposeTo = dispatch eventHandlerViewMailComposeTo
  f ViewMail _ = dispatch eventHandlerScrollingMailView
  f _ ScrollingHelpView = dispatch eventHandlerScrollingHelpView
  f _ ListOfFiles = dispatch eventHandlerComposeFileBrowser
  f _ ManageFileBrowserSearchPath = dispatch eventHandlerManageFileBrowserSearchPath
  f _ ConfirmDialog = dispatch eventHandlerConfirm
  f _ _ = dispatch nullEventHandler

-- | Handling of application events. These can be keys which are
-- pressed by the user or asynchronous events send by threads.
--
appEvent
  :: BrickEvent Name PurebredEvent -- ^ event
  -> EventM Name AppState ()
appEvent (VtyEvent ev) = do
  s <- get
  case view (asAsync . aAttachmentProcess) s of
    Nothing ->
      if view asAboutVisible s
      then handleAboutEvent ev
      else handleViewEvent (focusedViewName s) (focusedViewWidget s) ev
    Just worker -> when (ev `elem`
      [Vty.EvKey Vty.KEnter [], Vty.EvKey Vty.KEsc []]) $ do
        liftIO $ Async.cancel worker
        assign (asAsync . aAttachmentProcess) Nothing
appEvent appev@(AppEvent ev) = case ev of
  FromHBWidget tb ->
    case view HB.tbNameL tb of
      SearchThreadsEditor -> do
        submitted <- T.zoom (asThreadsView . miSearchThreadsEditor) (HB.handleAppEvent appev)
        mapM_ (\submission -> do
          runSearch (Data.Text.pack (HB.submittedLine submission))
          liftIO $ HB.acceptSubmission submission) submitted
      MailAttachmentOpenWithEditor -> do
        submitted <- T.zoom (asMailView . mvOpenCommand) (HB.handleAppEvent appev)
        mapM_ (\submission -> do
          openSubmittedCommand (HB.submittedLine submission)
          liftIO $ HB.acceptSubmission submission) submitted
      _ -> pure ()
  FromHaskeline _ -> pure ()
  HaskelineDied _ -> M.halt
  AttachmentProcessFinished gen result -> do
    curGen <- use (asAsync . aAttachmentGeneration)
    worker <- use (asAsync . aAttachmentProcess)
    when (gen == curGen && isJust worker) $ do
      assign (asAsync . aAttachmentProcess) Nothing
      either showError pure result
  NotifyNumThreads n gen -> do
    curGen <- use (asThreadsView . miListOfThreadsGeneration)
    when (gen == curGen) $
      modifying (asThreadsView . miThreads . listLength) (Just . (`mergeListLength` n))
  NotifyNewMailArrived n -> assign (asThreadsView . miNewMail) n
  InputValidated threadId err -> do
    current <- use (asAsync . aValidation)
    when (current == Just threadId) $ do
      allVisible <- gets (concat . visibleViewWidgets)
      case err of
        Just msg | view umContext msg `elem` allVisible ->
          -- Widget for this message is still visible, display the message.
          assign asUserMessage err
        _ ->
          -- Either Nothing (no error), or widget for this message is
          -- not visible.  Clear the existing message.
          assign asUserMessage Nothing
      assign (asAsync . aValidation) Nothing
appEvent _ = pure ()

initialViews :: Map.Map ViewName View
initialViews = Map.fromList
  [ (Threads, indexView)
  , (ViewMail, mailView)
  , (Help, helpView)
  , (ComposeView, composeView)
  , (FileBrowser, filebrowserView)
  ]

initialState
  :: Configuration
  -> BChan PurebredEvent
  -> Purebred.Storage.Server.Server
  -> (T.Text -> IO ())
  -> HaskelineWidgets
  -> IO AppState
initialState conf chan server sink widgets = do
  fb' <- FB.newFileBrowser
         FB.selectNonDirectories
         ListOfFiles
         (Just $ view (confFileBrowserView . fbHomePath) conf)

  let
    searchterms = view (confNotmuch . nmSearch) conf
    mi =
        ThreadsView
            (ListWithLength (L.list ListOfMails mempty 1) (Just (Exact 0)))
            (ListWithLength (L.list ListOfThreads mempty 1) (Just (Exact 0)))
            0
            0
            firstGeneration
            Nothing
            (view hwSearch widgets)
            (E.editorText ManageMailTagsEditor Nothing "")
            (E.editorText ManageThreadTagsEditor Nothing "")
            0
    mv = MailView
           Nothing
           Nothing
           emptyBodyPresentation
           Filtered
           (L.list MailListOfAttachments mempty 1)
           (E.editorText SaveToDiskPathEditor Nothing "")
           (view hwOpenCommand widgets)
           (E.editorText MailAttachmentPipeToEditor Nothing "")
           (E.editorText ScrollingMailViewFindWordEditor Nothing "")
           0 {- search match index -}
           NoSearch {- MatchInfo -}
    viewsettings =
        ViewSettings
        { _vsViews = initialViews
        , _vsFocusedView = focusRing [Threads, Mails, ViewMail, Help, ComposeView, FileBrowser]
        }
    path = view (confFileBrowserView . fbHomePath) conf
    fb = CreateFileBrowser
         fb'
         (statefulEditor $ E.editor ManageFileBrowserSearchPath Nothing path)
    undostack = UndoStack [] []
    mailboxes = view (confComposeView . cvIdentities) conf
    epoch = UTCTime (fromGregorian 2018 07 18) 1
    async = Async Nothing Nothing firstGeneration
    s = AppState conf chan server sink mi mv (initialCompose mailboxes) Nothing viewsettings fb undostack epoch async False
  execStateT (runSearch searchterms) s

-- | Application event loop.
theApp ::
     AppState -- ^ initial state
  -> App AppState PurebredEvent Name
theApp s =
    App
    { appDraw = drawUI
    , appChooseCursor = \st locations ->
        if view asAboutVisible st || isJust (view (asAsync . aAttachmentProcess) st)
        then Nothing
        else showFirstCursor st locations
    , appHandleEvent = appEvent
    , appStartEvent = pure ()
    , appAttrMap = const (view (asConfig . confTheme) s)
    }
