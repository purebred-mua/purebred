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
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Purebred.UI.Actions.List
  ( HasList(..)
  , HasToggleableList(..)
  , onListMove
  , (?>)
  , listUp
  , listDown
  , listJumpToStart
  , listJumpToEnd
  , toggleListItem
  , untoggleListItems
  , toggledOrSelectedItemHelper
  ) where

import Control.Lens
  (filtered, preuse, toListOf, use, view, assign, modifying, traversed, Field1(_1)
  , Field2(_2), Lens', Traversal')
import Control.Monad (when)
import Control.Monad.State (gets, MonadState)
import Data.Kind (Type)
import Data.MIME (MIMEMessage, WireEntity)
import Purebred.Types
  (Toggleable, Name(ListOfThreads, MailListOfAttachments, ComposeListOfAttachments
  , ScrollingMailView, ListOfMails), NotmuchThread, NotmuchMail, Action(..), AppState
  , miMarkedMails, miMarkedThreads, miListOfMails, miListOfThreads, mvAttachments
  , cAttachments, asThreadsView, asMailView, asCompose)
import Purebred.Types.Items (Items)
import qualified Brick.Widgets.List as L
import qualified Brick.Types as T
import qualified Data.Vector as Vector

-- | Contexts that have a navigable (Brick) list
class HasList (n :: Name) where
  type T n :: Type -> Type
  type E n
  list :: Lens' AppState (L.GenericList Name (T n) (E n))

instance HasList 'ListOfThreads where
  type T 'ListOfThreads = Items
  type E 'ListOfThreads = Toggleable NotmuchThread
  list = asThreadsView . miListOfThreads

instance HasList 'ListOfMails where
  type T 'ListOfMails = Vector.Vector
  type E 'ListOfMails = Toggleable NotmuchMail
  list = asThreadsView . miListOfMails

instance HasList 'ScrollingMailView where
  type T 'ScrollingMailView = Vector.Vector
  type E 'ScrollingMailView = Toggleable NotmuchMail
  list = asThreadsView . miListOfMails

instance HasList 'ComposeListOfAttachments where
  type T 'ComposeListOfAttachments = Vector.Vector
  type E 'ComposeListOfAttachments = MIMEMessage
  list = asCompose . cAttachments

instance HasList 'MailListOfAttachments where
  type T 'MailListOfAttachments = Vector.Vector
  type E 'MailListOfAttachments = WireEntity
  list = asMailView . mvAttachments

-- | contexts which have selectable items in a list
class
  ( HasList (n :: Name)
  , Traversable (T n)
  , L.Splittable (T n)
  , Semigroup (T n (E n))
  ) =>
      HasToggleableList n
  where

  type Inner n
  toggleState :: Lens' (E n) Bool
  inner :: Lens' (E n) (Inner n)
  markedCount :: Lens' AppState Int

  toggle :: T.EventM Name AppState ()
  toggle = do
    selected <- preuse (list @n . L.listSelectedElementL . toggleState @n)
    case selected of
      Nothing -> pure ()
      Just marked -> do
        modifying (list @n . L.listSelectedElementL . toggleState @n) not
        modifying (markedCount @n) (+ if marked then -1 else 1)

untoggleAll :: forall n m. (HasToggleableList n, MonadState AppState m) => m ()
untoggleAll = do
  assign (list @n . traversed . toggleState @n) False
  assign (markedCount @n) 0

-- | Traversal of selected items.
toggledItemsL :: forall n. (HasToggleableList n) => Traversal' AppState (Inner n)
toggledItemsL = list @n . traversed . filtered (view (toggleState @n)) . inner @n

instance HasToggleableList 'ListOfThreads where
  type Inner 'ListOfThreads = NotmuchThread
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedThreads

instance HasToggleableList 'ListOfMails where
  type Inner 'ListOfMails = NotmuchMail
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedMails

instance HasToggleableList 'ScrollingMailView where
  type Inner 'ScrollingMailView = NotmuchMail
  toggleState = _1
  inner = _2
  markedCount = asThreadsView . miMarkedMails

-- | Chain action that will only run next action if the selected list
-- item is different after the first action
--
onListMove, (?>)
  :: forall v ctx a. HasList ctx
  => Action v ctx a
  -> Action v ctx ()
  -> Action v ctx ()
onListMove (Action moveDesc move) (Action nextDesc next) =
  Action (moveDesc <> nextDesc) $ do
    before <- use (list @ctx . L.listSelectedL)
    _ <- move
    after <- use (list @ctx . L.listSelectedL)
    when
      (before /= after) next
(?>) = onListMove

listUp
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listUp = Action ["list up"] (modifying (list @ctx) L.listMoveUp)

listDown
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listDown = Action ["list down"] (modifying (list @ctx) L.listMoveDown)

listJumpToStart
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listJumpToStart = Action ["list top"] (modifying (list @ctx) (L.listMoveTo 0))

listJumpToEnd
  :: forall v ctx.  (HasList ctx, Foldable (T ctx), L.Splittable (T ctx))
  => Action v ctx ()
listJumpToEnd = Action ["list bottom"] (modifying (list @ctx) (L.listMoveTo (-1)))

-- | Toggles or untoggles the selected item.
--
toggleListItem :: forall v ctx. HasToggleableList ctx => Action v ctx ()
toggleListItem =
    Action
    { _aDescription = ["toggle selected state of a list item"]
    , _aAction = toggle @ctx
    }

untoggleListItems :: forall v ctx. HasToggleableList ctx => Action v ctx ()
untoggleListItems =
    Action
    { _aDescription = ["untoggle all selected list items"]
    , _aAction = untoggleAll @ctx
    }

-- | Operate over either toggled or a single selected list item
--
toggledOrSelectedItemHelper
  :: forall n m b.
     (HasToggleableList n, MonadState AppState m)
  => ([Inner n] -> m b)
  -> (Inner n -> Inner n)
  -> m ()
toggledOrSelectedItemHelper fx updateFx = do
  toggled   <- gets (toListOf (toggledItemsL @n))
  selected  <- gets (toListOf (list @n . L.listSelectedElementL . inner @n))
  if null toggled
    then fx selected >> modifying (list @n . L.listSelectedElementL . inner @n) updateFx
    else fx toggled >> modifying (toggledItemsL @n) updateFx
  pure ()
