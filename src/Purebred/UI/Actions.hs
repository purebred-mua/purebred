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
  , isDraftPath
  ) where

import Purebred.UI.Actions.Common
  (HasEditor(..)
  , HasName(..))
import Purebred.UI.Actions.List
  (onListMove
  , (?>)
  , listUp
  , listDown
  , listJumpToStart
  , listJumpToEnd
  , toggleListItem
  , untoggleListItems)
import Purebred.UI.Actions.Navigation
  (Completable(..)
  , quit
  , showAbout
  , chain
  , focus
  , (!*>)
  , switchView
  , debug
  , done
  , bindAction
  , ifte
  , abort
  , noop
  , (!?>))
import Purebred.UI.Actions.Scroll
  (Scrollable(..)
  , scrollUp
  , scrollDown
  , scrollPageUp
  , scrollPageDown
  , scrollNextMatch
  , scrollPreviousMatch
  , removeHighlights)
import Purebred.UI.Actions.Mail
  (displayMail
  , displayThreadMails
  , setUnread
  , toggleHeaders
  , selectNextUnread)
import Purebred.UI.Actions.Compose
  (invokeEditor
  , edit
  , hasActiveCompose
  , encapsulateMail
  , senderReply
  , groupReply
  , attachmentSenderReply
  , attachmentGroupReply
  , setCompositionActive
  , delete
  , handleConfirm
  , composeAsNew
  , initialCompose
  , newComposeFromMail
  , isDraftPath)
import Purebred.UI.Actions.Attachment
  (openAttachment
  , openWithCommand
  , openSubmittedCommand
  , pipeToCommand
  , saveAttachmentToPath)
import Purebred.UI.Actions.FileBrowser
  (createAttachments
  , fileBrowserToggleFile)
import Purebred.UI.Actions.Search
  (reloadList
  , cycleThreadSort
  , searchRelated
  , runSearch
  , listLengthNotifier)
import Purebred.UI.Actions.Tags
  (setMailTags
  , setThreadTags
  , undo
  , redo)
import Purebred.UI.Actions.AddressBook
  (fromAddressBook
  , fromAddressBookCC
  , fromAddressBookBCC
  , fromAddressBookThreads
  , fromAddressBookMail)

{- $overview

Actions are composible functions. They can be sequenced and used in
@Keybinding@s (see "Purebred.Types").

-}

{- $examples

This keybinding registered to backspace, scrolls a page up and
continues with the event loop:

@
Keybinding (EvKey KBS []) 'scrollPageUp'
@

This keybinding is used to change the view and focus to a different widget:

@
Keybinding (EvKey KEsc []) (switchView @@'Threads @@'ListOfThreads)
@
-}

{- $new_actions
New @Action@s are typically added when creating a @Keybinding@
first. Keep the 'Action' specific to the view and widget
(e.g. 'displayMail', or 'displayThreadMails'). You can access the full
@AppState@ in the Action's function including 'IO' (see
'createAttachments' as an example).

The implementation lives in the internal @Purebred.UI.Actions.*@
modules, grouped by responsibility. This module preserves the public
API used by configuration and keybindings.
-}

-- $keybinding_actions
-- These actions are used to sequence other actions together. Think of
-- it like glue functions.
--
