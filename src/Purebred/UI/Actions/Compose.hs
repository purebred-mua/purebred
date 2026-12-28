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
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Purebred.UI.Actions.Compose
  ( invokeEditor
  , edit
  , hasActiveCompose
  , encapsulateMail
  , senderReply
  , groupReply
  , attachmentSenderReply
  , attachmentGroupReply
  , setCompositionActive
  , delete
  , handleConfirm
  , composeAsNew
  , sendMail
  , initialCompose
  , newComposeFromMail
  , clearMailComposition
  ) where

import Brick.Widgets.Dialog (dialog, dialogSelection, Dialog)
import Control.Exception (IOException)
import Control.Lens
  ((&), filtered, firstOf, folded, preuse, preview, toListOf, to, use, uses, view
  , views, non, _Just, assign, modifying, over, set, traversed, At(at), ASetter'
  , Field2(_2))
import Control.Monad (when, (>=>))
import Control.Monad.Catch (MonadCatch, MonadMask, catch)
import Control.Monad.Except (runExceptT, MonadError, throwError, liftEither)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (gets, modify, MonadState(get))
import Data.Bifunctor (first)
import Data.CaseInsensitive (CI)
import Data.Foldable (Foldable(toList, fold))
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty(..))
import Data.MIME
  (buildMessage, defaultReplySettings, headerBCC, headerCC, headerDate, headerFrom
  , headerInReplyTo, headerReferences, headerSubject, headerTo, replyMode
  , AddrSpec(AddrSpec), Address(..), Domain(DomainDotAtom), HasHeaders(headers)
  , Headers(Headers), Mailbox(..), ReplyMode(..), decodeEncodedWords, CharsetLookup
  , attachments, contentDisposition, contentType, createMultipartMixedMessage
  , createTextPlainMessage, dispositionType, encapsulate, entities, filename
  , matchContentType, setTextPlainBody, DispositionType(Inline), MIMEMessage, WireEntity)
import Data.Maybe (fromMaybe)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Zipper (clearZipper, currentLine, insertMany)
import Data.Time (getZonedTime)
import Data.Vector.Lens (vector)
import Purebred.Parser.Address (parseMailboxList, parseAddressList)
import Purebred.Plugin.Internal (preSendHook, getPreSendHook)
import Purebred.Storage.Mail
  (findAutoview, entityToDisplay, entityToBytes, toQuotedMail, toMIMEMessage
  , takeFileName)
import Purebred.System (tryIO)
import Purebred.System.Process
  (proc, EntityCommand(EntityCommand), handleExitCodeTempfileContents, outputToText
  , tryReadProcessStderr, runEntityCommand, draftFileResoure, createDraftFilePath
  , createSentFilePath)
import Purebred.Types
  (ViewName(ViewMail, Threads, ComposeView), Name(ConfirmDialog, MailListOfAttachments
  , ScrollingMailView, SearchThreadsEditor, ButtonDiscard, ComposeFrom, ComposeTo
  , ComposeCc, ComposeBcc, ComposeSubject, ComposeListOfAttachments, ButtonKeep)
  , vsFocusedView, UserMessage, TagOp(AddTag), NotmuchMail, Action(..), AppState
  , Compose(Compose), ComposeLifecycle(Active, Idle), ComposeIntent(NewMail, Forward
  , Reply), ValidatedHeaders(ValidatedHeaders), RawHeaders(..), ConfirmDraft(..)
  , miListOfMails, mvMail, mvMailId, mvAttachments, mvBody, rhFrom, rhTo, rhCc, rhBcc
  , rhSubject, vhFrom, vhTo, vhCc, vhBcc, vhSubject, iReply, cFrom, cTo, cCc, cBcc
  , cSubject, cAttachments, cKeepDraft, cIntent, cLifecycle, cHeaders, nmDatabase
  , nmDraftTag, nmSentTag, nmRepliedTag, confEditor, confNotmuch, confMailView
  , confComposeView, confCharsets, confPlugins, cvSendMailCmd, cvIdentities
  , mvTextWidth, asConfig, storageServer, asThreadsView, asMailView, asCompose, asViews
  , mailTags, mailId)
import Purebred.Types.Error (Error(SendMailError, ProcessError, FileParseError))
import Purebred.Types.Presentation (BodyPresentation)
import Purebred.UI.Actions.Common
  (selectedItemHelper, stateSuspendAndResume, switchMode')
import Purebred.UI.Notifications
  (makeWarning, showError, showWarning, showInfo, showUserMessage)
import Purebred.UI.Views (toggleLastVisibleWidget)
import Purebred.UI.Widgets (statefulEditor, editEditorL)
import Purebred.Undo (reconcileTags, recordTagChanges)
import Purebred.Parser.ComposeIntent (serialiseComposeIntent, parseComposeIntent)
import System.Random (getStdRandom, uniform)
import qualified Brick
import qualified Purebred.Storage.Client
import qualified Data.IMF.Text as AddressText
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as B
import qualified Brick.Focus as Brick
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Data.ByteString.Lazy as LB
import qualified Brick.Types as T
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Purebred.Storage.Client (messageTagModifyById)


-- | Use this header to write our composition intention to serialised
-- draft mails
--
composeIntentHeader :: CI B.ByteString
composeIntentHeader = "X-Purebred-ComposeIntent"

-- | Reset the composition state for a new mail
--
clearMailComposition :: AppState -> AppState
clearMailComposition s =
    let mailboxes = view (asConfig . confComposeView . cvIdentities) s
    in s
        -- insert default from addresses
        & set asCompose (initialCompose mailboxes)
        -- reset the UI
        -- Note: Only replace the last widget on the Threads view with the
        -- SearchThreadsEditor. This is important if we abort mail composition
        -- when we're still looking at a list of threads. The composition can
        -- also be aborted in the composition editor, with which we would not
        -- want to replace anything. Implement #181 to fix this.
        . toggleLastVisibleWidget SearchThreadsEditor

-- | Suspends Purebred and invokes the configured editor.
--
invokeEditor :: ViewName -> Name -> Action v ctx ()
invokeEditor n w =
  Action
    ["invoke external editor"]
    (let updatePart t =
              modifying
                (asCompose . cAttachments)
                (\list' -> case L.listSelectedElement list' of
                    Nothing -> L.listInsert 0 (createTextPlainMessage t) list'
                    Just _ -> L.listModify (setTextPlainBody t) list')
         errormsg e =
           (ProcessError $
           "Editor exited abnormally ( " <>
           show e <> " ). Press Esc to continue.")
      in stateSuspendAndResume $
         runExceptT invokeEditor' >>=
         either (\e -> do
                    showError (errormsg e)
                    modify clearMailComposition
                    switchMode' n w
                ) updatePart)

-- | Suspends Purebred to invoke a command for editing an
-- attachment. Currently only supports re-editing the body text of an
-- e-mail.
--
edit :: Action 'ComposeView 'ComposeListOfAttachments ()
edit =
  Action
    ["edit file"]
    (stateSuspendAndResume (editAttachment ComposeView ComposeListOfAttachments))

-- | Check whether a mail composition is in progress.
hasActiveCompose :: Action v ctx Bool
hasActiveCompose =
    Action
    { _aDescription = ["return True if an active mail is composed"]
    , _aAction = uses (asCompose . cLifecycle) (== Active)
    }

-- | Update the AppState with a 'MIMEMessage'. The instance will have
-- the current selected 'MIMEMessage' encapsulated as an @inline@
-- message.
encapsulateMail :: Action 'ViewMail 'ScrollingMailView ()
encapsulateMail =
  Action
    { _aDescription = ["forward selected e-mail"]
    , _aAction = do
        mail <- use (asMailView . mvMail)
        case mail of
          Nothing -> showWarning "No mail selected for forwarding"
          Just m -> do
            charsets <- use (asConfig . confCharsets)
            let
              origSubj = views (headerSubject charsets) fold m
              origFrom = views (headerFrom charsets) AddressText.renderAddresses m
              newSubj = "[" <> origFrom <> ": " <> origSubj <> "]"
            modifying (asCompose . cAttachments)
              (L.listInsert 1 (encapsulate m) . L.listInsert 0 (createTextPlainMessage mempty))
            assign (asCompose . cIntent) Forward
            assign (asCompose . cLifecycle) Active
            modifying (asCompose . cSubject . editEditorL . E.editContentsL)
              (insertMany newSubj . clearZipper)
    }

-- | Update the 'AppState' with a quoted version of the currently
-- selected mail in order to reply to it.
--
senderReply, groupReply :: Action 'ViewMail 'ScrollingMailView Bool
senderReply = Action ["reply"] (mailReply ReplyToSender)
groupReply = Action ["group-reply"] (mailReply ReplyToGroup)

mailReply
  :: ReplyMode
  -> T.EventM Name AppState Bool
mailReply mode = do
  m <- preuse (asThreadsView .  miListOfMails . to L.listSelectedElement . _Just . _2 . _2)
  case m of
    Nothing -> showWarning "No mail selected" $> False
    Just _ -> do
      messageId <- use (asMailView . mvMailId)
      case messageId of
        Nothing -> showWarning "Inconsistent state: no reply messageId, but a mail was selected" $> False
        Just msgId -> do
          mail <- use (asMailView . mvMail)
          mbody <- use (asMailView . mvBody)
          replyWithMode mail mbody mode msgId


attachmentSenderReply, attachmentGroupReply :: Action 'ViewMail 'MailListOfAttachments Bool
attachmentSenderReply = Action ["reply to sender"] (attachmentReplyWithMode ReplyToSender)
attachmentGroupReply = Action ["reply to all"] (attachmentReplyWithMode ReplyToGroup)

attachmentReplyWithMode :: ReplyMode -> T.EventM Name AppState Bool
attachmentReplyWithMode mode =
      preuse (asThreadsView .  miListOfMails . to L.listSelectedElement . _Just . _2 . _2)
    >>= maybe
      (showWarning "No mail selected" $> False)
      (\_ -> do
         entity <- preuse (asMailView . mvAttachments . to L.listSelectedElement . _Just . _2)
         case entity of
          Nothing -> showWarning "No item selected" $> False
          Just attachment ->
            do
            charsets <- use (asConfig . confCharsets)
            textwidth <- use (asConfig . confMailView . mvTextWidth)
            s <- get
            runExceptT $ entityToDisplay attachment textwidth charsets (findAutoview s attachment)
            >>= either
              (\err -> showError err $> False)
              (\mbody -> do
                  msgId <- use (asMailView . mvMailId)
                  case msgId of
                    Nothing -> showWarning "Inconsistent state: no reply messageId, but a mail was selected" $> False
                    Just msgId' -> do
                      mail <- use (asMailView . mvMail)
                      replyWithMode mail mbody mode msgId'
              )
      )

replyWithMode
  :: Maybe MIMEMessage
  -> BodyPresentation
  -> ReplyMode
  -> B.ByteString
  -> T.EventM Name AppState Bool
replyWithMode mail mbody mode messageId = do
      charsets <- use (asConfig . confCharsets)
      case mail of
        Nothing -> do
          modifying (asViews . vsFocusedView) (Brick.focusSetCurrent Threads)
          showWarning "No mail selected for replying" $> False
        Just m -> do
          mailboxes <- use (asConfig . confComposeView . cvIdentities)
          let
            idents = case mailboxes of
              [] -> pure $ Mailbox Nothing (AddrSpec "CHANGE.ME" (DomainDotAtom $ "YOUR" :| ["DOMAIN"]))
              (x:xs) -> x :| xs
            settings = defaultReplySettings idents & set replyMode mode
          let
            quoted = toQuotedMail charsets settings mbody m
            setText l t = modifying (asCompose . l . editEditorL . E.editContentsL)
                                    (insertMany t . clearZipper)
          setText cTo (views (headerTo charsets) AddressText.renderAddresses quoted)
          setText cFrom (views (headerFrom charsets) AddressText.renderAddresses quoted)
          setText cSubject (views (headerSubject charsets) fold quoted)
          setText cCc (views (headerCC charsets) AddressText.renderAddresses quoted)
          assign (asCompose . cHeaders) $
            Headers []
              & set headerInReplyTo (view headerInReplyTo quoted)
              & set headerReferences (view headerReferences quoted)
          assign (asCompose . cLifecycle) Active
          modifying (asCompose . cAttachments) (insertOrReplaceAttachment quoted)
          modifying (asCompose . cIntent) (const $ Reply mode messageId)
          pure True

setCompositionActive :: Action v ctx ()
setCompositionActive = Action ["set mail composition lifecycle to active"] (assign (asCompose . cLifecycle) Active)

-- | Delete an attachment from a mail currently being composed.
--
-- TODO: could this be generalised over a type class?
-- (See https://github.com/purebred-mua/purebred/issues/366)
--
delete :: Action 'ComposeView 'ComposeListOfAttachments ()
delete =
    Action
    { _aDescription = ["delete entry"]
    , _aAction = do
        len <- uses (asCompose . cAttachments . L.listElementsL) length
        if len < 2
          then
            showWarning "You may not remove the only attachment"
          else
            use (asCompose . cAttachments . L.listSelectedL)
            >>= modifying (asCompose . cAttachments) . maybe id L.listRemove
    }

-- | Action to deal with a choice from the confirmation dialog.
--
handleConfirm :: Action 'ComposeView 'ConfirmDialog Bool
handleConfirm = Action ["handle confirmation"] keepOrDiscardDraft

-- | Edit an e-mail as a new mail. This is typically used by saving a
-- mail under composition for later and continuing the draft. Another
-- use case can be editing an already sent mail in order to send it to
-- anther recipient.
--
composeAsNew :: Action 'ViewMail 'ScrollingMailView Bool
composeAsNew = Action ["edit mail as new"] $ do
  msgId <- use (asMailView . mvMailId)
  case msgId of
    Nothing -> showWarning "No displayed mail ID for editing" $> False
    Just displayedId -> do
      mail <- preuse
        (asThreadsView . miListOfMails . L.listElementsL . traversed . _2
          . filtered ((== displayedId) . view mailId))
      case mail of
        Nothing -> showWarning "Displayed mail is not in the current thread" $> False
        Just displayedMail -> do
          pmail <- use (asMailView . mvMail)
          case pmail of
            Nothing -> showWarning "No mail displayed for editing" $> False
            Just _ -> do
              charsets <- use (asConfig . confCharsets)
              runExceptT (do
                intent <- restoreComposeIntent pmail displayedMail
                compose <- liftEither $ newComposeFromMail intent charsets pmail
                specialCaseForDraft displayedMail
                pure compose)
                >>= \case
                  Left err -> showError err $> False
                  Right c -> assign asCompose c $> True

-- | This is a special case workaround for draft mails used by
-- 'composeAsNew'. If the mail we're handling is a draft mail, remove
-- the draft on the file system, otherwise do nothing. That will
-- result in creating a copy mail object for non-draft mails.
--
specialCaseForDraft ::
     (MonadState AppState m, MonadIO m, MonadError Error m)
  => NotmuchMail
  -> m ()
specialCaseForDraft mail = do
  server <- use storageServer
  draftTag <- use (asConfig . confNotmuch . nmDraftTag)
  when (draftTag `elem` view mailTags mail)
    $ Purebred.Storage.Client.mailFilepath mail server
      >>= flip Purebred.Storage.Client.unindexFilePath server

-- | Restore the composition intention like reply from the draft message
-- If this is not a draft, default to new mail
--
restoreComposeIntent
  :: (MonadIO m, MonadError Error m, MonadState AppState m)
  => Maybe MIMEMessage
  -> NotmuchMail
  -> m ComposeIntent
restoreComposeIntent draft displayMail = do
  draftTag <- use (asConfig . confNotmuch . nmDraftTag)
  restore draft (draftTag `elem` view mailTags displayMail)
  where
    restore _ False = pure NewMail
    restore m True = do
     let hdr = sequenceA $ preview (_Just . headers . at composeIntentHeader . _Just . to parseComposeIntent) m
     case hdr of
       Right Nothing -> pure NewMail
       Right (Just intent) -> pure intent
       Left _ -> do
         server <- use storageServer
         fp <- Purebred.Storage.Client.mailFilepath displayMail server
         let errMsg = "Invalid composition intent; draft preserved. Repair or remove X-Purebred-ComposeIntent and retry."
         throwError (FileParseError fp errMsg)


-- | Build the MIMEMessage, sanitize filepaths, serialize and send it
--
sendMail :: (MonadState AppState m, MonadCatch m, MonadIO m) => m Bool
sendMail = do
  charsets <- use (asConfig . confCharsets)
  result <- gets (validateComposeFields . extractRawHeaders)
  replytype <- preuse (asCompose . cIntent . iReply . _2)
  case result of
    Left msg -> showUserMessage msg $> False
    Right hdrs -> do
      let mailbuilder m = m
                & set (headerFrom charsets) (Single <$> view vhFrom hdrs)
                & set (headerTo charsets) (view vhTo hdrs)
                & set (headerCC charsets) (view vhCc hdrs)
                & set (headerBCC charsets) (view vhBcc hdrs)
      buildMail (view vhSubject hdrs) mailbuilder $ \bs -> do
        r <- runExceptT (trySendAndCatch bs)
        case r of
          Left err -> showError err $> False
          Right _ -> do
            archiveSentMail bs
            tagRepliedMail replytype
            pure True

tagRepliedMail
  :: (MonadState AppState m, MonadIO m)
  => Maybe B.ByteString
  -> m ()
tagRepliedMail replytype = do
  server <- use storageServer
  repliedTag <- use (asConfig . confNotmuch . nmRepliedTag)
  case replytype of
      Nothing -> pure ()
      Just messageId -> do
        tagResult <- runExceptT $
          Purebred.Storage.Client.messageTagModifyById [AddTag repliedTag] messageId server
          >>= \changes -> recordTagChanges [changes] *> reconcileTags [view _2 changes]
        either showError pure tagResult

archiveSentMail :: (MonadState AppState m, MonadIO m) => B.Builder -> m ()
archiveSentMail builder = do
  server <- use storageServer
  maildir <- use (asConfig . confNotmuch . nmDatabase)
  sentTag <- use (asConfig . confNotmuch . nmSentTag)
  r <- runExceptT(do
            fp <- createSentFilePath maildir
            tryIO $ LB.writeFile fp (B.toLazyByteString builder)
            Purebred.Storage.Client.indexFilePath fp [sentTag] server
            )
  either showError pure r

extractRawHeaders :: AppState -> RawHeaders
extractRawHeaders s =
  RawHeaders
    { _rhFrom = view (asCompose . cFrom . editEditorL . E.editContentsL . to currentLine) s,
      _rhTo = view (asCompose . cTo . editEditorL . E.editContentsL . to currentLine) s,
      _rhCc = view (asCompose . cCc . editEditorL . E.editContentsL . to currentLine) s,
      _rhBcc = view (asCompose . cBcc . editEditorL . E.editContentsL . to currentLine) s,
      _rhSubject = view (asCompose . cSubject . editEditorL . E.editContentsL . to currentLine) s
    }

validateComposeFields ::
  RawHeaders ->
  Either UserMessage ValidatedHeaders
validateComposeFields raw = do
  from <- parseField ComposeFrom parseMailboxList (view rhFrom raw)
  when (null from) $
    Left (makeWarning ComposeFrom "From must contain at least one mailbox")
  to' <- parseField ComposeTo parseAddressList (view rhTo raw)
  cc <- parseField ComposeCc parseAddressList (view rhCc raw)
  bcc <- parseField ComposeBcc parseAddressList (view rhBcc raw)
  let subject = view rhSubject raw
      hasRecipient (Single _) = True
      hasRecipient (Group _ mailboxes) = not (null mailboxes)
  if any hasRecipient (to' <> cc <> bcc)
    then pure $ ValidatedHeaders from to' cc bcc subject
    else Left $ makeWarning ComposeTo "At least one recipient is required"
  where
    parseField
      :: Name
      -> (T.Text -> Either String a)
      -> T.Text
      -> Either UserMessage a
    parseField widget parser =
      first (makeWarning widget . T.pack) . parser

-- | Build a mail with common headers, sanitize it, run pre-send hooks and
-- serialize it before executing the continuation.
buildMail
  :: (MonadState AppState m, MonadIO m)
  => T.Text
  -> (MIMEMessage -> MIMEMessage)
  -> (B.Builder -> m a)
  -> m a
buildMail subject mailbuilder k = do
  charsets <- use (asConfig . confCharsets)
  now <- liftIO getZonedTime
  attachments' <- uses (asCompose . cAttachments . L.listElementsL) toList
  cHdrs <- use (asCompose . cHeaders)
  mail <- case attachments' of
    [x] -> pure x
    x:xs -> do
      boundary <- getStdRandom uniform
      pure $ createMultipartMixedMessage boundary (x :| xs)
    [] ->
      -- Shouldn't happen (user should be prevented from deleting the
      -- last attachment).  If it does happen, send an empty body.
      pure $ createTextPlainMessage mempty

  let referencesHdr = view headerReferences cHdrs
      replyToHdr = view headerInReplyTo cHdrs
      m = mailbuilder mail
        & set (headerSubject charsets) (Just subject)
        & set headerDate (Just now)
        & set headerInReplyTo replyToHdr
        & set headerReferences referencesHdr
        & sanitizeMail charsets
  -- run pre-send hooks
  hooks <- uses (asConfig . confPlugins) (fmap (getPreSendHook . view preSendHook))
  m' <- use asConfig >>= runReaderT (foldr (>=>) pure hooks m)
  k (buildMessage m')

-- | Send the mail, but catch and show an error if it happened.
trySendAndCatch
  :: (MonadState AppState m, MonadIO m, MonadCatch m, MonadError Error m)
  => B.Builder -> m ()
trySendAndCatch m = do
  cmd <- use (asConfig . confComposeView . cvSendMailCmd)
  defMailboxes <- use (asConfig . confComposeView . cvIdentities)
  (liftIO (cmd m) >>= either throwError (const $ assign asCompose (initialCompose defMailboxes)))
    `catch` (throwError . SendMailError . (show :: IOException -> String))

-- | santize the mail before we send it out
-- Note: currently only strips away path names from files
sanitizeMail :: CharsetLookup -> MIMEMessage -> MIMEMessage
sanitizeMail charsets =
  over (attachments . headers . contentDisposition . traversed . filename charsets) takeFileName

initialCompose :: [Mailbox] -> Compose
initialCompose mailboxes =
  Compose
    (statefulEditor $ E.editorText ComposeFrom (Just 1) (AddressText.renderMailboxes mailboxes))
    (statefulEditor $ E.editorText ComposeTo (Just 1) "")
    (statefulEditor $ E.editorText ComposeCc (Just 1) "")
    (statefulEditor $ E.editorText ComposeBcc (Just 1) "")
    (statefulEditor $ E.editorText ComposeSubject (Just 1) "")
    (L.list ComposeListOfAttachments mempty 1)
    initialDraftConfirmDialog
    NewMail
    Idle
    (Headers [])

-- | Set the compose state from an existing mail. This is typically
-- used for re-editing draft mails.
newComposeFromMail :: ComposeIntent -> CharsetLookup -> Maybe MIMEMessage -> Either Error Compose
newComposeFromMail intent charsets m =
  let subject = preview (_Just . headerSubject charsets . _Just) m
      decodeAddressNames
        :: CharsetLookup
        -> [Address]
        -> [Address]
      decodeAddressNames c = map decodeAddress
        where
            decodeName = decodeEncodedWords c . T.encodeUtf8
            decodeMailbox (Mailbox n addrSpec) =
              Mailbox (decodeName <$> n) addrSpec
            decodeAddress (Single mbx) = Single (decodeMailbox mbx)
            decodeAddress (Group n mailboxes) =
              Group (decodeName n) (map decodeMailbox mailboxes)
      addressHeader
        :: CI B.ByteString
        -> (T.Text -> Either String [Address])
        -> T.Text
      addressHeader n parser =
        let raw = fromMaybe "" $ preview (_Just . headers . at n . _Just . to (T.decodeUtf8With lenientDecode)) m
         in case parser raw of
              -- fields are fully parsable, but we'll have to return
              -- encoded names back to avoid rendering something like
              -- =?utf-8?Q?Do in front of a mailbox
              (Right addresses) -> AddressText.renderAddresses $ decodeAddressNames charsets addresses
              _ -> raw
      from = addressHeader "from" (fmap (map Single) . parseMailboxList)
      to' = addressHeader "to" parseAddressList
      cc = addressHeader "cc" parseAddressList
      bcc = addressHeader "bcc" parseAddressList
      orEmpty = view (non "")
   in do
    attachments' <- traverse (toMIMEMessage charsets) (toListOf (_Just . entities) m)
    pure $ Compose
        (statefulEditor $ E.editorText ComposeFrom (Just 1) from)
        (statefulEditor $ E.editorText ComposeTo (Just 1) to')
        (statefulEditor $ E.editorText ComposeCc (Just 1) cc)
        (statefulEditor $ E.editorText ComposeBcc (Just 1) bcc)
        (statefulEditor $ E.editorText ComposeSubject (Just 1) (orEmpty subject))
        (L.list ComposeListOfAttachments (view vector attachments') 1)
        initialDraftConfirmDialog
        intent
        Active
        (Headers []
          & set headerInReplyTo (maybe [] (view headerInReplyTo) m)
          & set headerReferences (maybe [] (view headerReferences) m))

initialDraftConfirmDialog :: Dialog ConfirmDraft Name
initialDraftConfirmDialog = dialog
  (Just (Brick.txt "Keep draft?"))
  (Just (ButtonKeep, [("Keep", ButtonKeep, Keep), ("Discard", ButtonDiscard, Discard)]))
  50

-- | Serialise the WireEntity and write it to a temporary file. If no WireEntity
-- exists (e.g. composing a new mail) just use the empty file. When the
-- serialising fails, we return an error. Once the editor exits, read the
-- contents from the temporary file, delete it and create a MIME message out of
-- it. Set it in the Appstate.
invokeEditor' ::
     (MonadError Error m, MonadIO m, MonadState AppState m, MonadMask m)
  => m T.Text
invokeEditor' = do
  maildir <- use (asConfig . confNotmuch . nmDatabase)
  cmd <- use (asConfig . confEditor)
  maybeEntity <- preuse (asCompose . cAttachments . to L.listSelectedElement . _Just . _2 . to getTextPlainPart . _Just)
  let
    mkEntity :: (MonadError Error m) => m B.ByteString
    mkEntity = maybe (pure mempty) entityToBytes maybeEntity
    entityCmd = EntityCommand handleExitCodeTempfileContents
      (draftFileResoure maildir) (\_ fp -> proc cmd [fp]) tryReadProcessStderr
  fmap outputToText . runEntityCommand . entityCmd =<< mkEntity

editAttachment ::
     (MonadState AppState m, MonadIO m, MonadMask m) => ViewName -> Name -> m ()
editAttachment n w =
  selectedItemHelper (asCompose . cAttachments) $ \m ->
    case preview (headers . contentDisposition . folded . dispositionType) m of
      Just Inline ->
        let updatePart t =
              modifying
                (asCompose . cAttachments)
                (\list' -> case L.listSelectedElement list' of
                    Nothing -> L.listInsert 0 (createTextPlainMessage t) list'
                    Just _ -> L.listModify (setTextPlainBody t) list')
            errormsg e =
              ProcessError $
              "Editor exited abnormally ( " <>
              show e <> " ). Press Esc to continue."
         in runExceptT invokeEditor' >>=
            either (\e -> showError (errormsg e) *> switchMode' n w) updatePart
      _ -> showWarning "Not yet implemented. See #182"

-- | Insert or replace a fully prepared reply
--
insertOrReplaceAttachment ::
  MIMEMessage
  -> L.List Name MIMEMessage
  -> L.List Name MIMEMessage
insertOrReplaceAttachment newPart l =
  case L.listSelectedElement l of
    Nothing -> L.listInsert 0 newPart l
    Just _ ->
        -- replace
        L.listModify (const newPart) l

getTextPlainPart :: MIMEMessage -> Maybe WireEntity
getTextPlainPart = firstOf (entities . filtered f)
  where
  f = matchContentType "text" (Just "plain") . view (headers . contentType)

keepOrDiscardDraft :: (MonadIO m, MonadState AppState m) => m Bool
keepOrDiscardDraft = do
  r <- use (asCompose . cKeepDraft . to dialogSelection)
  case fmap snd r of
    Just Keep -> keepDraft
      >>= \case
      Left err -> showError err *> pure False
      Right _ -> showInfo "Draft saved" *> modify clearMailComposition *> pure True
    _anyOtherFailures -> do
      showInfo "Draft discarded"
      modify clearMailComposition
      pure True

keepDraft :: (MonadState AppState m, MonadIO m) => m (Either Error ())
keepDraft = do
  charsets <- use (asConfig . confCharsets)
  s <- get
  let hdrs = extractRawHeaders s
  let
    setHeaderWithFallback
      :: T.Text
      -> (T.Text -> Either String a)
      -> ASetter' MIMEMessage a
      -> ASetter' MIMEMessage (Maybe B.ByteString)
      -> MIMEMessage
      -> MIMEMessage
    setHeaderWithFallback rawText parser headerSetter setter =
        case parser rawText of
          Right addrs -> set headerSetter addrs
          Left _ -> set setter (Just $ T.encodeUtf8 rawText)
    mailbuilder m = m
                & setHeaderWithFallback (view rhFrom hdrs)
                (fmap (map Single) . parseMailboxList) (headerFrom charsets) (headers . at "from")
                & setHeaderWithFallback (view rhTo hdrs)
                parseAddressList (headerTo charsets) (headers . at "to")
                & setHeaderWithFallback (view rhCc hdrs)
                parseAddressList (headerCC charsets) (headers . at "cc")
                & setHeaderWithFallback (view rhBcc hdrs)
                parseAddressList (headerBCC charsets) (headers . at "bcc")
                & set (headers . at composeIntentHeader) (Just $ serialiseComposeIntent (view (asCompose . cIntent) s))
  buildMail (view rhSubject hdrs) mailbuilder $ \bs -> do
    server <- use storageServer
    maildir <- use (asConfig . confNotmuch . nmDatabase)
    draftTag <- use (asConfig . confNotmuch . nmDraftTag)
    runExceptT ( do
        fp <- createDraftFilePath maildir
        tryIO $ LB.writeFile fp (B.toLazyByteString bs)
        Purebred.Storage.Client.indexFilePath fp [draftTag] server )
