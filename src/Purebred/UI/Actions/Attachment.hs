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

module Purebred.UI.Actions.Attachment
  ( openAttachment
  , openWithCommand
  , openSubmittedCommand
  , pipeToCommand
  , saveAttachmentToPath
  ) where

import Brick.BChan (writeBChan)
import Control.Lens
  ((&), filtered, firstOf, preview, to, use, uses, _Just, assign, modifying, set
  , traversed, Ixed(ix), Field2(_2))
import Control.Monad (void)
import Control.Monad.Catch (MonadMask)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Monad.State (MonadState(get))
import Data.List.NonEmpty (NonEmpty(..))
import Data.MIME (HasHeaders(headers), contentType)
import Data.Text.Zipper (clearZipper, currentLine)
import Purebred.Storage.Mail (entityToBytes, writeEntityToPath)
import Purebred.System.Process
  (byteStringInput, proc, setStdin, TempfileOnExit(KeepTempfile)
  , EntityCommand(EntityCommand), ccRunProcess, handleExitCodeThrow, outputToText
  , tryReadProcessStderr, tryReadProcessStderrManaged, runEntityCommand, emptyResource)
import Purebred.Types
  (ViewState(Visible), ViewName(ViewMail), Name(SaveToDiskPathEditor
  , MailAttachmentPipeToEditor, MailListOfAttachments, StatusBar
  , MailAttachmentOpenWithEditor), veState, vLayers, vFocus, vsViews
  , PurebredEvent(AttachmentProcessFinished), nextGeneration, Action(..), AppState
  , mvAttachments, mvSaveToDiskPath, mvOpenCommand, mvPipeCommand, confMailView
  , mvMailcap, aAttachmentProcess, aAttachmentGeneration, asConfig, bChan, asMailView
  , asUserMessage, asViews, asAsync)
import Purebred.Types.Mailcap
  (CopiousOutput(..), MakeProcess(..), MailcapHandler(..)
  , mailcapHandlerToEntityCommand)
import Purebred.UI.Actions.Common
  (hide, selectedItemHelper, stateSuspendAndResume, switchMode')
import Purebred.UI.Notifications (showError, showWarning, showInfo, makeWarning)
import qualified Control.Concurrent.Async as Async
import qualified Brick.Widgets.Edit as E
import qualified Brick.Haskeline as HB
import qualified Brick.Widgets.List as L
import qualified Data.ByteString.Lazy as LB
import qualified Brick.Types as T
import qualified Data.Text as T

openAttachment :: Action 'ViewMail ctx ()
openAttachment =
  Action
  { _aDescription = ["open attachment with external command"]
  , _aAction = do
      s <- get
      let
        match ct = firstOf (asConfig . confMailView . mvMailcap . traversed
                            . filtered (`fst` ct)
                            . _2) s
        maybeCommand =
          match
          =<< preview (asMailView . mvAttachments . to L.listSelectedElement . _Just . _2 . headers . contentType) s
      case maybeCommand of
        Just cmd -> openCommand' cmd
        Nothing -> do
          let l = asViews . vsViews . ix ViewMail
          assign (l . vFocus) MailAttachmentOpenWithEditor
          assign (l . vLayers . ix 0 . ix MailAttachmentOpenWithEditor . veState) Visible
  }

-- | Open the selected entity with the command given from the editor widget.
--
openWithCommand :: Action 'ViewMail 'MailAttachmentOpenWithEditor ()
openWithCommand =
  Action
    { _aDescription = ["ask for command to open attachment"]
    , _aAction = do
      w <- use (asMailView . mvOpenCommand)
      liftIO $ HB.submitLine w
    }

openSubmittedCommand :: String -> T.EventM Name AppState ()
openSubmittedCommand cmd =
  case cmd of
    (x:xs) ->
      openCommand' (MailcapHandler (Process (x :| xs) []) IgnoreOutput KeepTempfile)
    [] -> assign asUserMessage (Just $ makeWarning StatusBar "Empty command")

-- | Pipe the selected entity to the command given from the editor widget.
--
pipeToCommand :: Action 'ViewMail 'MailAttachmentPipeToEditor ()
pipeToCommand =
  Action
  { _aDescription = ["pipe to external command"]
  , _aAction = do
      cmd <- uses (asMailView . mvPipeCommand . E.editContentsL) (T.unpack . currentLine)
      stateSuspendAndResume (pipeCommand' cmd)
  }

-- | Save a currently selected attachment to the given path on
-- disk. Shows an error if the path is invalid or can not be written
-- to.
saveAttachmentToPath :: Action 'ViewMail 'SaveToDiskPathEditor ()
saveAttachmentToPath =
  Action
  { _aDescription = ["save attachment to disk"]
  , _aAction =
      selectedItemHelper (asMailView . mvAttachments) $ \ent -> do
        filePath <- uses (asMailView . mvSaveToDiskPath . E.editContentsL) (T.unpack . currentLine)
        runExceptT (writeEntityToPath filePath ent)
          >>= either
            (\e -> do
              showError e
              modifying (asMailView . mvSaveToDiskPath . E.editContentsL) clearZipper )
            (\fp -> showInfo ("Attachment saved to: " <> T.pack fp)
            )
  }

-- | Launch an attachment viewer asynchronously, using the handler's
-- temporary-file policy. Completion and errors are reported to the UI.
openCommand' :: MailcapHandler -> T.EventM Name AppState ()
openCommand' cmd =
  selectedItemHelper (asMailView . mvAttachments) $ \ent -> do
    hide ViewMail 0 MailAttachmentOpenWithEditor
    switchMode' ViewMail MailListOfAttachments
    chan <- use bChan
    modifying (asAsync . aAttachmentGeneration) nextGeneration
    gen <- use (asAsync . aAttachmentGeneration)
    worker <- liftIO $ Async.async $ do
      result <- runExceptT (void $ go ent)
      writeBChan chan (AttachmentProcessFinished gen result)
    assign (asAsync . aAttachmentProcess) (Just worker)
  where
    go ent = do
      bytes <- entityToBytes ent
      let entCmd = mailcapHandlerToEntityCommand cmd bytes
                   & set ccRunProcess tryReadProcessStderrManaged
      runEntityCommand entCmd

-- | Pass the serialized WireEntity to a Bytestring as STDIN to the process. No
-- temporary file is used. If either no WireEntity exists (e.g. none selected)
-- or it can not be serialised an error is returned.
pipeCommand' :: (MonadIO m, MonadMask m, MonadState AppState m) => FilePath -> m ()
pipeCommand' cmd
  | null cmd = showWarning "Empty command"
  | otherwise = do
      let
        go ent = do
          bytes <- entityToBytes ent
          let
            entCmd = EntityCommand
              handleExitCodeThrow
              emptyResource
              (\b _ -> setStdin (byteStringInput $ LB.fromStrict b) (proc cmd []))
              tryReadProcessStderr
              bytes
          outputToText <$> runEntityCommand entCmd
      selectedItemHelper (asMailView . mvAttachments) $ \ent ->
        runExceptT (go ent) >>= either showError (const $ pure ())
