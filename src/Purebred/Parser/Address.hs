-- This file is part of purebred
-- Copyright (C) 2026 Róman Joost
--
-- purebred is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- purebred is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with purebred.  If not, see <http://www.gnu.org/licenses/>.

-- | Whole-field address parsing. Empty lists are allowed; required-field
-- checks belong to the caller.
module Purebred.Parser.Address
  ( parseMailboxList
  , parseAddressList
  ) where

import Data.Attoparsec.Text (Parser, parseOnly)
import Data.IMF (Address, Mailbox)
import qualified Data.IMF.Text as AddressText
import Data.Text (Text)

import Purebred.Types.Parser.Text (niceEndOfInput)

parseMailboxList :: Text -> Either String [Mailbox]
parseMailboxList = parseComplete AddressText.mailboxList

parseAddressList :: Text -> Either String [Address]
parseAddressList = parseComplete AddressText.addressList

parseComplete :: Parser a -> Text -> Either String a
parseComplete parser = parseOnly (parser <* niceEndOfInput)
