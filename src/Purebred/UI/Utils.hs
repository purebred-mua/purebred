-- This file is part of purebred
-- Copyright (C) 2017-2020 Fraser Tweedale and Róman Joost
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

{-# LANGUAGE OverloadedStrings #-}

-- | Utility functions for UI
module Purebred.UI.Utils
  ( titleize
  , Titleize
  , safeLast
  , sanitiseLine
  ) where

import Data.Char (GeneralCategory(Format), generalCategory)
import Data.Text (Text, pack)
import qualified Data.Text as T

import Purebred.Types
import Purebred.Types.IFC (sanitiseText)


-- | Make untrusted text safe for a single display row without changing
-- the underlying header, tag or filename. Unicode format characters
-- (including bidi controls and zero-width joiners) become U+FFFD.
sanitiseLine :: Text -> Text
sanitiseLine = sanitiseText . T.map subst . T.replace "\r\n" "\n"
  where
    subst '\r' = ' '
    subst '\n' = ' '
    -- Format characters are not covered by isControl, and terminals and
    -- Vty can disagree about their width or text-reordering effects.
    subst c
      | generalCategory c == Format = '\xfffd'
      | otherwise = c

-- | Show a descriptive name
--
class Titleize a where
  titleize :: a -> Text

instance Titleize Name where
  titleize ListOfMails = "List of Mails"
  titleize ListOfThreads = "List of Threads"
  titleize ManageThreadTagsEditor = "Edit Labels of Threads"
  titleize ManageMailTagsEditor = "Edit Labels of Mails"
  titleize SearchThreadsEditor = "Search Editor"
  titleize ScrollingMailView = "Mail Viewer"
  titleize ComposeTo = "Editor to Compose a new Mail"
  titleize ComposeFrom = "Editor to Compose a new Mail"
  titleize ComposeSubject = "Editor to Compose a new Mail"
  titleize ListOfFiles = "Directory Listing"
  titleize ComposeListOfAttachments = "Attachments"
  titleize ManageFileBrowserSearchPath = "Filepath for Directory Listing"
  titleize MailAttachmentOpenWithEditor = "Open With Editor"
  titleize MailAttachmentPipeToEditor = "Pipe to Editor"
  titleize m = pack $ show m

instance Titleize ViewName where
  titleize a = pack $ show a

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast (x:xs) = Just (foldl (\_ a -> a) x xs)
