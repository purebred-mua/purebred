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
{-# LANGUAGE OverloadedStrings #-}

module Purebred.Parser.ComposeIntent
  ( serialiseComposeIntent
  , parseComposeIntent
  ) where

import Control.Applicative ((<|>))
import Data.Functor (($>), (<&>))
import Data.Attoparsec.ByteString (string, endOfInput)
import Data.Attoparsec.ByteString.Char8
  ( Parser, parseOnly, isSpace, char, takeWhile1 )
import qualified Data.ByteString as B
import Purebred.Types (ComposeIntent(..))
import Data.MIME (ReplyMode(..))

parseComposeIntent :: B.ByteString -> Either String ComposeIntent
parseComposeIntent = parseOnly (parseIntent <* endOfInput)

parseIntent :: Parser ComposeIntent
parseIntent = (string "NewMail" $> NewMail)
  <|> (string "Forward" $> Forward)
  <|> parseReply

parseReply :: Parser ComposeIntent
parseReply =
  (string "ReplyToSender" *> char ' ' *> takeMessageId <&> Reply ReplyToSender)
  <|> (string "ReplyToGroup" *> char ' ' *> takeMessageId <&> Reply ReplyToGroup)
  where
   takeMessageId = takeWhile1 (not . isSpace)

serialiseComposeIntent :: ComposeIntent -> B.ByteString
serialiseComposeIntent NewMail = "NewMail"
serialiseComposeIntent Forward = "Forward"
serialiseComposeIntent (Reply ReplyToSender messageId) = "ReplyToSender " <> messageId
serialiseComposeIntent (Reply ReplyToGroup messageId) = "ReplyToGroup " <> messageId
