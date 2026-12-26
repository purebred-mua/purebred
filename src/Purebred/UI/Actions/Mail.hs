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

module Purebred.UI.Actions.Mail
  ( displayMail
  , displayThreadMails
  , setUnread
  , toggleHeaders
  , selectNextUnread
  ) where

import Control.Lens (toListOf, use, uses, view, assign, modifying, Field2(_2))
import Control.Monad.Except (runExceptT)
import Control.Monad.State (MonadState(get))
import Data.Functor.Identity (Identity(..))
import Data.MIME (entities)
import Data.Vector.Lens (vector)
import Purebred.Storage.Mail (parseMail, bodyToDisplay)
import Purebred.Storage.Tags (hasTag)
import Purebred.Types
  (ViewName(ViewMail, Threads), Name(ScrollingMailView, ListOfMails, ListOfThreads
  , MailListOfAttachments), vsFocusedView, ListLength(Exact), TagOp(AddTag, RemoveTag)
  , Action(..), AppState, HeadersState(Filtered, ShowAll), listList, listLength
  , miMails, miMarkedMails, miListOfMails, miListOfThreads, mvMail, mvMailId
  , mvHeadersState, mvAttachments, mvSearchIndex, mvMatchInfo, mvBody, nmNewTag
  , confNotmuch, confMailView, confCharsets, mvTextWidth, mvPreferredContentType
  , asConfig, storageServer, asThreadsView, asMailView, asViews, mailId)
import Purebred.Types.Presentation (MatchInfo(NoSearch))
import Purebred.UI.Actions.Common (selectedItemHelper)
import Purebred.UI.Actions.Scroll (Scrollable(..))
import Purebred.UI.Actions.Tags (updateReadState)
import Purebred.UI.Notifications (showError)
import qualified Brick
import qualified Purebred.Storage.Client
import qualified Brick.Focus as Brick
import qualified Brick.Widgets.List as L
import qualified Brick.Types as T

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
