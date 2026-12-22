{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.About
  ( renderAbout
  , handleAboutEvent
  , aboutContributors
  , authors
  ) where

import Brick
  ( EventM, Widget(..), Size(..), ViewportType(Vertical), availHeight, getContext
  , padAll, txt, vBox, vLimit, viewport, viewportScroll
  , vScrollBy, vScrollPage, vScrollToBeginning, vScrollToEnd, withAttr
  )
import qualified Brick.Types as Brick
import Brick.Widgets.Center (hCenter)
import Brick.Widgets.Dialog (dialog, renderDialog)
import Control.Lens (assign)
import qualified Data.Text as T
import Data.Version (showVersion)
import Graphics.Vty (Event(..), Key(..))

import Purebred.Types
  ( AppState, Name(..), asAboutVisible )
import Purebred.UI.Attr (aboutTitleAttr)
import Purebred.Version (version, releaseContributors)

authors :: [T.Text]
authors = ["Fraser Tweedale", "Róman Joost"]

aboutContributors :: [T.Text]
aboutContributors = filter (`notElem` authors) releaseContributors

renderAbout :: Widget Name
renderAbout = Widget Fixed Fixed $ do
  context <- getContext
  -- Reserve the border, body padding and Close button outside the viewport.
  let bodyHeight = min (length rows) (max 1 (availHeight context - 5))
  render $ renderDialog
    (dialog (Just (txt "About Purebred"))
      (Just (ButtonCloseAbout, [("Close", ButtonCloseAbout, ())])) 64)
    (padAll 1 (vLimit bodyHeight (viewport AboutBody Vertical (vBox rows))))
  where
    rows =
      [ hCenter $ withAttr aboutTitleAttr $
          txt ("Purebred " <> T.pack (showVersion version))
      , hCenter $ txt "A terminal mail user agent built around notmuch."
      , txt " "
      , hCenter (txt "Authors")
      ] <> fmap (hCenter . txt) authors <>
      [ txt " "
      , hCenter (txt "Contributors to this release:")
      ] <> fmap (hCenter . txt) contributors
    contributors = if null aboutContributors
      then ["No additional contributors in this release range."]
      else aboutContributors

handleAboutEvent :: Event -> EventM Name AppState ()
handleAboutEvent (EvKey key []) = case key of
  KEnter -> close
  KEsc -> close
  KChar 'q' -> close
  KUp -> vScrollBy scroller (-1)
  KDown -> vScrollBy scroller 1
  KChar 'k' -> vScrollBy scroller (-1)
  KChar 'j' -> vScrollBy scroller 1
  KPageUp -> vScrollPage scroller Brick.Up
  KPageDown -> vScrollPage scroller Brick.Down
  KHome -> vScrollToBeginning scroller
  KEnd -> vScrollToEnd scroller
  _ -> pure ()
  where
    close = assign asAboutVisible False
    scroller = viewportScroll AboutBody
handleAboutEvent _ = pure ()
