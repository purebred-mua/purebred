-- This file is part of purebred
-- Copyright (C) 2017-2026 Róman Joost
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

{-# OPTIONS_GHC -fno-warn-unused-do-bind #-}


{-# OPTIONS_GHC -fno-warn-unused-do-bind #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE OverloadedStrings #-}

module UAT.AddressBook
  ( testAddressBookExpansion
  ) where

import UAT.Common

import System.FilePath.Posix ((</>))
import qualified Data.Text.Encoding as T
import Test.Tasty.Tmux


testAddressBookExpansion :: PurebredTestCase
testAddressBookExpansion = purebredTmuxSession "addressbook expands To: by nick sub string" $
  \step -> do
    startApplication

    step "start composition"
    sendKeys "m" (Substring "From")

    step "accept default"
    sendKeys "Enter" (Substring "To: ")
    capture >>= put
    assertRegexS ("To:[[:blank:]]+" <> buildAnsiRegex ["37"] [] [] <> "[[:blank:]]+[[:space:]]")

    step "enter substring nick alias"
    sendKeys "je\t" (Substring "Jennifer Charles")

    step "add an additional address"
    sendKeys ", el\t" (Regex "jencharles.*elwood")

    step "accept receipients"
    sendKeys "\r" (Substring "Subject:")

    step "enter subject"
    sendLine "test subject" (Substring "~")

    step "enter mail body"
    sendKeys "iThis is a test body" (Substring "body")

    step "exit insert mode in vim"
    sendKeys "Escape" (Substring "body")

    step "exit vim"
    sendKeys ": x\r" (Regex "To:\\s\"Jennifer")

    capture >>= put
    assertRegexS (T.encodeUtf8 "To: \"Jennifer Charles\" <jencharles@example\\.test>,.*鈴木")
    assertRegexS "Bcc:[[:space:]]+$"
    assertRegexS "Cc:[[:space:]]+$"

    step "edit Bcc"
    sendKeys "b" (Regex $ "Bcc: " <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+$")

    step "query address for Bcc field"
    sendKeys "bob\t" (Regex $ "Bcc: " <> buildAnsiRegex [] ["37"] [] <> "\"Robby Cullen")

    step "accept Bcc"
    sendKeys "\r" (Regex "Bcc:\\s\"Robby Cullen")

    step "edit CC"
    sendKeys "c" (Regex $ "Cc: " <> buildAnsiRegex [] ["37"] [] <> "[[:space:]]+$")

    step "query address for CC field"
    sendKeys "ad\t" (Regex $ "Cc: " <> buildAnsiRegex [] ["37"] [] <> "\"Addy Mc. Donald")

    step "accept CC"
    sendKeys "\r" (Regex "Cc:\\s\"Addy Mc. Donald")

setUpPendingSearchConfig :: FilePath -> IO ()
setUpPendingSearchConfig confdir = do
  -- Keep the submission queued until the subsequent action has run by
  -- executing both in a single Brick handler.
  writeFile (confdir </> "purebred.hs") $ unlines
    [ "{-# LANGUAGE DataKinds #-}"
    , "{-# LANGUAGE OverloadedStrings #-}"
    , "{-# LANGUAGE TypeApplications #-}"
    , "import Purebred"
    , "main :: IO ()"
    , "main = purebred [usePlugin . tweakConfig $"
    , "  over (confIndexView . ivSearchThreadsKeybindings)"
    , "    ([ Keybinding (EvKey KEnter [])"
    , "         (done"
    , "           *> switchView @'Threads @'ListOfThreads"
    , "           *> switchView @'Threads @'SearchThreadsEditor"
    , "           *> abort"
    , "           *> switchView @'Threads @'ListOfThreads)"
    , "     , Keybinding (EvKey (KFun 2) []) (done !*> searchRelated)"
    , "     ] <>)]"
    ]
  precompileConfig confdir
