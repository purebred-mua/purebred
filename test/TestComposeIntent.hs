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

module TestComposeIntent (tests) where

import qualified Data.ByteString.Char8 as B
import Data.MIME (ReplyMode(..))
import Purebred.Parser.ComposeIntent (parseComposeIntent, serialiseComposeIntent)
import Purebred.Types (ComposeIntent(..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck
  ( Property, counterexample, elements, forAllShrink, listOf1, once
  , shrinkList, testProperty, (===) )

tests :: TestTree
tests = testGroup "compose intent parsing tests"
  [ testProperty "new mail round-trips" $ once (roundTrip NewMail)
  , testProperty "forward round-trips" $ once (roundTrip Forward)
  , testProperty "reply to sender round-trips" $ replyRoundTrip ReplyToSender
  , testProperty "reply to group round-trips" $ replyRoundTrip ReplyToGroup
  ]

replyRoundTrip :: ReplyMode -> Property
replyRoundTrip mode =
  forAllShrink
    (listOf1 $ elements "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-/=?^_`{|}~")
    (filter (not . null) . shrinkList (const []))
    (\localPart -> roundTrip (Reply mode (B.pack (localPart <> "@example.test"))))

roundTrip :: ComposeIntent -> Property
roundTrip intent =
  let encoded = serialiseComposeIntent intent
  in counterexample ("encoded intent: " <> show encoded) $
    case parseComposeIntent encoded of
      Left err -> counterexample err False
      Right decoded -> intentFields decoded === intentFields intent

intentFields :: ComposeIntent -> (String, Maybe B.ByteString)
intentFields NewMail = ("new", Nothing)
intentFields Forward = ("forward", Nothing)
intentFields (Reply ReplyToSender messageId) = ("sender", Just messageId)
intentFields (Reply ReplyToGroup messageId) = ("group", Just messageId)
