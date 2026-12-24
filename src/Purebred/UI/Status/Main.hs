-- This file is part of purebred
-- Copyright (C) 2018-2026 Róman Joost and Fraser Tweedale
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

{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Status.Main
  ( statusbar
  , rescheduleMailcheck
  ) where

import Brick.BChan (BChan, writeBChan)
import Brick.Types
  (Widget(..), Size(..), Viewport, vpTop, vpSize, vpContentSize, getContext, availWidth)
import Brick.Widgets.Core
  (Padding(..), hBox, txt, strWrap, withAttr, padRight, vLimit, unsafeLookupViewport, textWidth)
import Brick.Widgets.Center (hCenter)
import qualified Brick.Widgets.List  as L
import Control.Monad.Except (runExceptT)
import Control.Monad (void)
import Control.Lens
import Control.Concurrent (forkIO, threadDelay)
import Data.Text (Text)
import qualified Data.Text as T

import Purebred.Storage.Client (Server, countMessages)
import Purebred.Types
import Purebred.Types.Presentation (MatchInfo(MatchCount))
import Purebred.UI.Attr
  ( statusbarAttr, statusbarErrorAttr, statusbarInfoAttr, statusbarWarningAttr )
import Purebred.UI.Views (focusedViewWidget, focusedViewName)

checkForNewMail :: BChan PurebredEvent -> Server -> Text -> Delay -> IO ()
checkForNewMail chan server query delay = do
  r <- runExceptT (countMessages query server)
  case r of
    Left _ -> pure ()
    Right n -> notify n *> rescheduleMailcheck chan server query delay
  where
    notify = writeBChan chan . NotifyNewMailArrived

rescheduleMailcheck :: BChan PurebredEvent -> Server -> Text -> Delay -> IO ()
rescheduleMailcheck chan server query delay =
  void $ forkIO (threadDelay (toMilisecond delay) *> checkForNewMail chan server query delay)
    where
      toMilisecond (Seconds x) = x * 1000000
      toMilisecond (Minutes x) = x * 60 * 1000000

renderUserMessage :: UserMessage -> Widget Name
renderUserMessage (UserMessage _ (Warning t)) = withAttr statusbarWarningAttr $ hCenter $ txt t
renderUserMessage (UserMessage _ (Info t)) = withAttr statusbarInfoAttr $ hCenter $ txt t
renderUserMessage (UserMessage _ (Error e)) = withAttr statusbarErrorAttr $ hCenter $ strWrap (show e)

statusbar :: AppState -> Widget Name
statusbar s =
    case view asUserMessage s of
        Just m -> renderUserMessage m
        Nothing -> renderStatusbar s

renderStatusbar :: AppState -> Widget Name
renderStatusbar s = withAttr statusbarAttr $ vLimit 1 $ hBox
  [ padRight Max (renderFocusedContext s)
  , txt $ T.concat ["  " <> t | t <- indicators, not (T.null t)]
  ]
  where
    indicators = [newMailIndicator s, matchesIndicator s, undoRedoIndicator s]

renderFocusedContext :: AppState -> Widget Name
renderFocusedContext s = Widget Greedy Fixed $ do
  context <- getContext
  progress <-
    if focusedViewName s == ViewMail
      && focusedViewWidget s `elem` [ScrollingMailView, ScrollingMailViewFindWordEditor]
    then fmap readingProgress <$> unsafeLookupViewport ScrollingMailView
    else pure Nothing
  let description = focusedContext s
  render $ case progress of
    Nothing -> txt description
    Just (label, percentage)
      | let barWidth = min 20 (availWidth context - textWidth description - textWidth label - 5)
      , barWidth >= 8 ->
          let filled = barWidth * percentage `div` 100
              bar = "[" <> T.replicate filled "#" <> T.replicate (barWidth - filled) "-" <> "]"
          in hBox [txt description, hCenter (txt (bar <> " " <> label))]
      | otherwise -> txt (description <> " | " <> label)

focusedContext :: AppState -> Text
focusedContext s = T.intercalate " | " $ case focusedViewWidget s of
    ListOfThreads -> threadContext
    SearchThreadsEditor -> "Search mail" : threadContext
    ManageThreadTagsEditor -> [tagScope "thread" "threads" markedThreads threads]
    ListOfMails -> messageContext
    ScrollingMailView -> messageContext
    ManageMailTagsEditor -> [tagScope "message" "messages" markedMails mails]
    ScrollingMailViewFindWordEditor -> "Find in message" : messageContext
    MailListOfAttachments -> [attachmentPosition]
    MailAttachmentOpenWithEditor -> ["Open attachment", attachmentPosition]
    MailAttachmentPipeToEditor -> ["Pipe attachment", attachmentPosition]
    SaveToDiskPathEditor -> ["Save attachment", attachmentPosition]
    ListOfFiles -> ["Attach files"]
    ManageFileBrowserSearchPath -> ["Change directory"]
    ComposeFrom -> ["Compose: From"]
    ComposeTo -> [if focusedViewName s == ViewMail then "Forward: To" else "Compose: To"]
    ComposeCc -> ["Compose: Cc"]
    ComposeBcc -> ["Compose: Bcc"]
    ComposeSubject -> ["Compose: Subject"]
    ComposeListOfAttachments ->
      ["Compose", currentItem "Part" "parts" (views (asCompose . cAttachments) lwl s)]
    ComposeHeaders -> ["Compose"]
    ConfirmDialog -> ["Save draft?"]
    ScrollingHelpView -> ["Help"]
    _ -> [viewLabel (focusedViewName s)]
  where
    threads = view (asThreadsView . miThreads) s
    mails = view (asThreadsView . miMails) s
    markedThreads = view (asThreadsView . miMarkedThreads) s
    markedMails = view (asThreadsView . miMarkedMails) s
    threadContext =
      currentItem "Thread" "threads" threads : markedIndicator markedThreads
        <> ["Sort: " <> threadSortLabel (view (asConfig . confNotmuch . nmThreadSort) s)]
    messageContext = currentItem "Message" "messages" mails : markedIndicator markedMails
    attachmentPosition = currentItem "Attachment" "attachments" (views (asMailView . mvAttachments) lwl s)

threadSortLabel :: Sort -> Text
threadSortLabel SortNewestFirst = "newest"
threadSortLabel SortOldestFirst = "oldest"
threadSortLabel SortMessageId = "message ID"
threadSortLabel SortUnsorted = "unsorted"

readingProgress :: Viewport -> (Text, Int)
readingProgress vp
  | top <= 0 || scrollable <= 0 = ("Top", 0)
  | top >= scrollable = ("Bottom", 100)
  | otherwise = (T.pack (show percentage) <> "%", percentage)
  where
    percentage = max 1 (min 99 (100 * top `div` scrollable))
    top = view vpTop vp
    scrollable = views vpContentSize snd vp - views vpSize snd vp

markedIndicator :: Int -> [Text]
markedIndicator n = [T.pack (show n) <> " marked" | n > 0]

tagScope :: Text -> Text -> Int -> ListWithLength t e -> Text
tagScope label plural n (ListWithLength l _)
  | n > 0 = "Tag " <> T.pack (show n) <> " marked " <> if n == 1 then label else plural
  | Just _ <- view L.listSelectedL l = "Tag current " <> label
  | otherwise = "No " <> plural <> " to tag"

viewLabel :: ViewName -> Text
viewLabel Threads = "Threads"
viewLabel Mails = "Messages"
viewLabel ViewMail = "Read message"
viewLabel ComposeView = "Compose"
viewLabel Help = "Help"
viewLabel FileBrowser = "Attach files"

matchesIndicator :: AppState -> Text
matchesIndicator s =
  let
    matchInfo = view (asMailView . mvMatchInfo) s
    i = view (asMailView . mvSearchIndex) s
  in
    case matchInfo of
      MatchCount n
        | focusedViewName s == ViewMail
        , focusedViewWidget s `elem` [ListOfMails, ScrollingMailView, ScrollingMailViewFindWordEditor]
        , n > 0 ->
          T.pack (show (i + 1) <> " of " <> show n <> " matches")
      _ ->
        ""

newMailIndicator :: AppState -> Text
newMailIndicator s
  | browsingMail s
  , Just _ <- view (asConfig . confNotmuch . nmHasNewMailCheckDelay) s
  , n > 0 = "New: " <> T.pack (show n)
  | otherwise = ""
  where
    n = view (asThreadsView . miNewMail) s

undoRedoIndicator :: AppState -> Text
undoRedoIndicator s =
  "↶ " <> T.pack (show undos) <> " " <> T.pack (show redos) <> " ↷"
  where
    undos = length $ view (asUndoStack . usUndo) s
    redos = length $ view (asUndoStack . usRedo) s

browsingMail :: AppState -> Bool
browsingMail s = focusedViewName s `elem` [Threads, Mails, ViewMail]
  && focusedViewWidget s `notElem` [ComposeFrom, ComposeTo, ComposeCc, ComposeBcc, ComposeSubject]

currentItem :: Text -> Text -> ListWithLength t e -> Text
currentItem label plural (ListWithLength l len) =
  maybe
    ("No " <> plural)
    (\i -> label <> " " <> T.pack (show (i + 1) <> " of " <> maybe "?" showLength len))
    (view L.listSelectedL l)

showLength :: ListLength -> String
showLength (Exact n) = show n
showLength (AtLeast n) = show n <> "+"

-- | Convenience function for promoting a brick list to a 'ListWithLength',
-- using 'length' on the underlying list.
lwl :: (Foldable t) => L.GenericList Name t e -> ListWithLength t e
lwl l = ListWithLength l (views L.listElementsL (Just . Exact . length) l)
