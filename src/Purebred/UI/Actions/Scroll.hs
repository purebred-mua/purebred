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

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Actions.Scroll
  ( Scrollable(..)
  , scrollUp
  , scrollDown
  , scrollPageUp
  , scrollPageDown
  , scrollNextMatch
  , scrollPreviousMatch
  , scrollMatch
  , removeHighlights
  , resetMatchingWords
  ) where

import Control.Lens (use, assign, modifying)
import Data.Text.Zipper (clearZipper)
import Purebred.Types
  (ViewName(ViewMail), Name(ScrollingHelpView, ScrollingMailView), Action(..)
  , AppState, mvFindWordEditor, mvSearchIndex, mvMatchInfo, mvBody, asMailView)
import Purebred.Types.Presentation
  (BodyPresentation(substringSearch), MatchInfo(MatchCount, NoSearch))
import Purebred.UI.Notifications (showWarning)
import qualified Brick
import qualified Brick.Widgets.Edit as E
import qualified Brick.Types as T

-- | Scrollable is an abstraction over Brick's viewport scroller in
-- order to support viewing larger amounts of text.
--
class Scrollable (n :: Name) where
  makeViewportScroller :: Brick.ViewportScroll Name

instance Scrollable 'ScrollingMailView where
  makeViewportScroller = Brick.viewportScroll ScrollingMailView

instance Scrollable 'ScrollingHelpView where
  makeViewportScroller = Brick.viewportScroll ScrollingHelpView

scrollUp :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollUp = Action
  { _aDescription = ["scroll up"]
  , _aAction = Brick.vScrollBy (makeViewportScroller @ctx) (-1)
  }

scrollDown :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollDown = Action
  { _aDescription = ["scroll down"]
  , _aAction = Brick.vScrollBy (makeViewportScroller @ctx) 1
  }

scrollPageUp :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollPageUp = Action
  { _aDescription = ["page up"]
  , _aAction = Brick.vScrollPage (makeViewportScroller @ctx) T.Up
  }

scrollPageDown :: forall ctx v. (Scrollable ctx) => Action v ctx ()
scrollPageDown = Action
  { _aDescription = ["page down"]
  , _aAction = Brick.vScrollPage (makeViewportScroller @ctx) T.Down
  }

scrollNextMatch :: Action v ctx ()
scrollNextMatch =
  Action
    { _aDescription = ["scroll to next match in mail body"]
    , _aAction = scrollMatch (+ 1)
    }

scrollPreviousMatch :: Action v ctx ()
scrollPreviousMatch =
  Action
    { _aDescription = ["scroll to previous match in mail body"]
    , _aAction = scrollMatch (subtract 1)
    }

-- | Scroll to a particular match, the index of which can be calculated
-- from the current index.  So:
--
-- - `(+1)` → scroll to next match
-- - `(-1)` → scroll to previous match
-- - `(const 0)` → scroll to first match
--
-- The result index "wraps" to the size of the match set.
--
-- If the match set is empty, display a warning.
--
scrollMatch :: (Int -> Int) -> T.EventM Name AppState ()
scrollMatch f = do
  Brick.invalidateCacheEntry ScrollingMailView
  matchInfo <- use (asMailView . mvMatchInfo)
  case matchInfo of
    NoSearch      -> showWarning "No search"
    MatchCount 0  -> showWarning "No match"
    MatchCount n  -> do
      i <- use (asMailView . mvSearchIndex)
      let i' = f i `mod` fromIntegral n
      assign (asMailView . mvSearchIndex) i'

-- | Removes any highlighting done by searching in the body text
--
removeHighlights :: Action 'ViewMail 'ScrollingMailView ()
removeHighlights =
  Action
    { _aDescription = ["remove search results highlights"]
    , _aAction = resetMatchingWords
    }

-- | Clear substring-search dialog and reset search result
--
resetMatchingWords :: T.EventM Name AppState ()
resetMatchingWords = do
  -- clear search dialog unconditionally
  modifying (asMailView . mvFindWordEditor . E.editContentsL) clearZipper

  -- reset MailView fields and dump render cache, but only
  -- if there previously was a non-empty search result
  oldMatchInfo <- use (asMailView . mvMatchInfo)
  case oldMatchInfo of
    MatchCount n | n > 0 -> do
      oldBody <- use (asMailView . mvBody)
      let (matchInfo, newBody) = substringSearch oldBody ""
      assign (asMailView . mvBody) newBody
      assign (asMailView . mvMatchInfo) matchInfo
      assign (asMailView . mvSearchIndex) 0
      Brick.invalidateCacheEntry ScrollingMailView
    _ -> pure ()
