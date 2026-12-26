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

module Purebred.UI.Actions.AddressBook
  ( fromAddressBook
  , fromAddressBookCC
  , fromAddressBookBCC
  , fromAddressBookThreads
  , fromAddressBookMail
  ) where

import Control.Lens (use, uses, modifying)
import Control.Monad.Except (runExceptT, MonadError)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.State (MonadState)
import Data.MIME (Address)
import Data.Maybe (fromMaybe)
import Data.Text.Zipper (clearZipper, currentLine, insertMany)
import Purebred.Storage.AddressBook (queryAddresses)
import Purebred.Types
  (ViewName(ComposeView, ViewMail, Threads), Name(ComposeTo, ComposeBcc, ComposeCc)
  , Action(Action), AppState, cTo, cCc, cBcc, confAddressBook, asConfig, asCompose)
import Purebred.Types.Error (Error)
import Purebred.UI.Notifications (showError)
import Purebred.UI.Utils (safeLast)
import Purebred.UI.Widgets (editEditorL)
import qualified Data.Attoparsec.Text as AT
import qualified Data.IMF.Text as AddressText
import qualified Brick.Widgets.Edit as E
import qualified Brick.Types as T
import qualified Data.Text as T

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
