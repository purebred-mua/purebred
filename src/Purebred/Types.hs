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
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

{- |

Core types and optics for Purebred.

-}
module Purebred.Types
  ( -- * Application state
    AppState(..)
  , asConfig
  , bChan
  , storageServer
  , logSink
  , asThreadsView
  , asMailView
  , asCompose
  , asUserMessage
  , asViews
  , asFileBrowser
  , asUndoStack
  , asLocalTime
  , Async(..)
  , asAsync
  , asAboutVisible

    -- ** Threads and Mails Lists
  , ThreadsView(..)
  , miListOfMails
  , miListOfThreads
  , miListOfThreadsGeneration
  , miListNotifier
  , miSearchThreadsEditor
  , miMailTagsEditor
  , miThreadTagsEditor
  , miThreads
  , miMarkedThreads
  , miNewMail
  , miMails
  , miMarkedMails
  , NotmuchMail(..)
  , mailSubject
  , mailFrom
  , mailDate
  , mailTags
  , mailId
  , mailThreadId
  , NotmuchThread(..)
  , thSubject
  , thAuthors
  , thDate
  , thTags
  , thReplies
  , thId
  , TagOp(..)

    -- ** Undo Operations
  , MailTagSnapshot(..)
  , Undoable(..)
  , UndoStack(..)
  , usUndo
  , usRedo

    -- ** Mail Viewer
  , MailView(..)
  , mvMail
  , mvMailId
  , mvBody
  , mvAttachments
  , mvSaveToDiskPath
  , mvOpenCommand
  , mvPipeCommand
  , mvFindWordEditor
  , mvSearchIndex
  , mvMatchInfo

    -- ** Mail Composer
  , Compose(..)
  , ComposeIntent(..)
  , ComposeLifecycle(..)
  , iReply
  , RawHeaders(..)
  , rhFrom
  , rhTo
  , rhCc
  , rhBcc
  , rhSubject
  , ValidatedHeaders(..)
  , vhFrom
  , vhTo
  , vhCc
  , vhBcc
  , vhSubject
  , cFrom
  , cTo
  , cCc
  , cBcc
  , cSubject
  , cAttachments
  , cKeepDraft
  , cIntent
  , cLifecycle
  , cHeaders
  , cDraftFilePath
  , ConfirmDraft(..)

    -- ** File Browser
  , FileBrowser(..)
  , fbEntries
  , fbSearchPath
  , FileSystemEntry(..)
  , fsEntryName

    -- ** Concurrent actions
  , aValidation
  , aAttachmentProcess
  , aAttachmentGeneration

    -- ** Widgets
  , HeadersState(..)

    -- ** Keybindings
  , Keybinding(..)
  , kbEvent
  , kbAction
  , Action(..)
  , aDescription
  , aAction

    -- * Configuration
  , UserConfiguration
  , Configuration(..)
  , confTheme
  , confNotmuch
  , confEditor
  , confMailView
  , confIndexView
  , confComposeView
  , confHelpView
  , confDefaultView
  , confFileBrowserView
  , confCharsets
  , confPlugins
  , confAddressBook
  , confHaskeline

    -- ** Notmuch Configuration
  , NotmuchSettings(..)
  , ThreadLoadStrategy(..)
  , nmSearch
  , nmDatabase
  , nmDraftFolder
  , nmThreadLoadStrategy
  , nmThreadSort
  , nmNewTag
  , nmDraftTag
  , nmSentTag
  , nmRepliedTag
  , nmHasNewMailSearch
  , nmHasNewMailCheckDelay
  , Delay(..)
  , Tag
  , Sort(..)

  -- ** Mail Viewer
  , MailViewSettings(..)
  , mvIndexRows
  , mvTextWidth
  , mvHeadersToShow
  , mvPreferredContentType
  , mvHeadersState
  , mvMailcap

  -- *** Mail Viewer Keybindings
  , mvKeybindings
  , mvManageMailTagsKeybindings
  , mvMailListOfAttachmentsKeybindings
  , mvOpenWithKeybindings
  , mvPipeToKeybindings
  , mvFindWordEditorKeybindings
  , mvSaveToDiskKeybindings
  , mvToKeybindings

  -- ** Threads Viewer
  , IndexViewSettings(..)
  -- *** Threads Viewer Keybindings
  , ivBrowseThreadsKeybindings
  , ivSearchThreadsKeybindings
  , ivManageThreadTagsKeybindings
  , ivFromKeybindings
  , ivToKeybindings
  , ivSubjectKeybindings
  , ivTagReplacementMap

  -- ** Mail Composer
  , ComposeViewSettings(..)
  , cvSendMailCmd
  , cvIdentities
  -- *** Mail Composer Keybindings
  , cvFromKeybindings
  , cvToKeybindings
  , cvCcKeybindings
  , cvBccKeybindings
  , cvSubjectKeybindings
  , cvListOfAttachmentsKeybindings
  , cvConfirmKeybindings

  -- ** Help Viewer
  , HelpViewSettings(..)
  , hvKeybindings

  -- ** File Browser
  , FileBrowserSettings(..)
  , fbHomePath
  -- *** Keybindings
  , fbKeybindings
  , fbSearchPathKeybindings

  -- ** AddressBook
  , AddressBook(..)
  , addressBookSearch

  -- ** HaskelineSettings
  , HaskelineSettings(..)
  , hsSearchWidget
  , hsOpenCommand
  , HaskelineWidgetConfig(..)
  , hwcAutoAddHistory
  , hwcHistoryFile

  -- * Internals
  , ListWithLength(..)
  , listList
  , listLength
  , HaskelineWidgets(..)
  , hwSearch
  , hwOpenCommand

  , module Purebred.Types.Event
  , module Purebred.Types.UI
  , module Purebred.Types.String
  ) where

import Prelude hiding (Word)

import GHC.Generics (Generic)

import Brick.AttrMap (AttrMap)
import Brick.BChan (BChan)
import Brick.Types (EventM)
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import qualified Brick.Widgets.FileBrowser as FB
import Brick.Widgets.Dialog (Dialog)
import Control.DeepSeq (NFData(rnf), force)
import Control.Lens
import Control.Concurrent (ThreadId)
import qualified Control.Concurrent.Async as Async
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as B
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Graphics.Vty.Input.Events as Vty
import Data.Time (UTCTime)
import qualified Data.CaseInsensitive as CI
import qualified Data.Vector as V

import Notmuch (Sort(..), Tag)
import Data.MIME

import qualified Brick.Haskeline as HB
import {-# SOURCE #-} Purebred.Plugin.Internal
import Purebred.Storage.Server
import Purebred.Types.Error
import Purebred.Types.Event
import Purebred.Types.Items
import Purebred.Types.Mailcap
import Purebred.Types.UI
import Purebred.Types.String
import Purebred.Types.Presentation
import Purebred.Types.AddressBook
import Purebred.UI.Widgets (StatefulEditor)

{-# ANN module ("HLint: ignore Avoid lambda" :: String) #-}


-- | A brick list, with a field that optionally contains its length.
--
-- Rather than reading the length from the underlying list, to support
-- lazy loading we have a separate field that optionally contains the
-- length.  Widgets should read the length from this field and must
-- handle the @Nothing@ case.
--
-- For strict lists (e.g. Vector-based) the length can be recorded when
-- constructed.  For lazy lists, it is left empty and updated as chunks
-- are loaded: 'AtLeast' while more may follow, 'Exact' once the end
-- has been reached.
--
data ListWithLength t a = ListWithLength (L.GenericList Name t a) (Maybe ListLength)

listList :: Lens' (ListWithLength t a) (L.GenericList Name t a)
listList f (ListWithLength a b) = (\a' -> ListWithLength a' b) <$> f a
{-# ANN listList ("HLint: ignore Avoid lambda using `infix`" :: String) #-}

listLength :: Lens' (ListWithLength t a) (Maybe ListLength)
listLength f (ListWithLength a b) = (\b' -> ListWithLength a b') <$> f b


-- | A view showing a list of threads.
-- This is the default view of the Purebred on startup.
--
data ThreadsView = ThreadsView
    { _miListOfMails  :: ListWithLength V.Vector (Toggleable NotmuchMail)
    , _miListOfThreads :: ListWithLength Items (Toggleable NotmuchThread)
    , _miMarkedMails :: !Int
    , _miMarkedThreads :: !Int
    , _miListOfThreadsGeneration :: Generation
    , _miListNotifier :: Maybe ThreadId
    , _miSearchThreadsEditor :: HB.Widget Name PurebredEvent
    , _miMailTagsEditor :: E.Editor T.Text Name
    , _miThreadTagsEditor :: E.Editor T.Text Name
    , _miNewMail :: Int
    }

miMails :: Lens' ThreadsView (ListWithLength V.Vector (Toggleable NotmuchMail))
miMails = lens _miListOfMails (\m v -> m { _miListOfMails = v })

miThreads :: Lens' ThreadsView (ListWithLength Items (Toggleable NotmuchThread))
miThreads = lens _miListOfThreads (\m v -> m { _miListOfThreads = v})

miMarkedMails :: Lens' ThreadsView Int
miMarkedMails = lens _miMarkedMails (\m n -> m { _miMarkedMails = n })

miMarkedThreads :: Lens' ThreadsView Int
miMarkedThreads = lens _miMarkedThreads (\m n -> m { _miMarkedThreads = n })

miListOfMails :: Lens' ThreadsView (L.GenericList Name V.Vector (Toggleable NotmuchMail))
miListOfMails = miMails . listList

miListOfThreads :: Lens' ThreadsView (L.GenericList Name Items (Toggleable NotmuchThread))
miListOfThreads = miThreads . listList

miListOfThreadsGeneration :: Lens' ThreadsView Generation
miListOfThreadsGeneration =
  lens _miListOfThreadsGeneration (\s b -> s { _miListOfThreadsGeneration = b })

miListNotifier :: Lens' ThreadsView (Maybe ThreadId)
miListNotifier = lens _miListNotifier (\s n -> s { _miListNotifier = n })

miSearchThreadsEditor :: Lens' ThreadsView (HB.Widget Name PurebredEvent)
miSearchThreadsEditor = lens _miSearchThreadsEditor (\m v -> m { _miSearchThreadsEditor = v})

miMailTagsEditor :: Lens' ThreadsView (E.Editor T.Text Name)
miMailTagsEditor = lens _miMailTagsEditor (\m v -> m { _miMailTagsEditor = v})

miThreadTagsEditor :: Lens' ThreadsView (E.Editor T.Text Name)
miThreadTagsEditor = lens _miThreadTagsEditor (\m v -> m { _miThreadTagsEditor = v})

miNewMail :: Lens' ThreadsView Int
miNewMail = lens _miNewMail (\m v -> m { _miNewMail = v})

data HeadersState = ShowAll | Filtered

data MailView = MailView
    { _mvMail :: Maybe MIMEMessage
    , _mvMailId :: Maybe B.ByteString -- ^ Notmuch ID of the displayed message.
    , _mvBody :: BodyPresentation
    , _mvHeadersState :: HeadersState
    , _mvAttachments :: L.List Name WireEntity
    , _mvSaveToDiskPath :: E.Editor T.Text Name
    , _mvOpenCommand:: HB.Widget Name PurebredEvent
    , _mvPipeCommand :: E.Editor T.Text Name
    , _mvFindWordEditor :: E.Editor T.Text Name
    , _mvSearchIndex :: Int
    , _mvMatchInfo :: MatchInfo
    }

mvMail :: Lens' MailView (Maybe MIMEMessage)
mvMail = lens _mvMail (\mv pm -> mv { _mvMail = pm })

mvMailId :: Lens' MailView (Maybe B.ByteString)
mvMailId = lens _mvMailId (\mv mid -> mv { _mvMailId = mid })

mvHeadersState :: Lens' MailView HeadersState
mvHeadersState = lens _mvHeadersState (\mv hs -> mv { _mvHeadersState = hs })

mvAttachments :: Lens' MailView (L.List Name WireEntity)
mvAttachments = lens _mvAttachments (\mv hs -> mv { _mvAttachments = hs })

mvSaveToDiskPath :: Lens' MailView (E.Editor T.Text Name)
mvSaveToDiskPath = lens _mvSaveToDiskPath (\mv hs -> mv { _mvSaveToDiskPath = hs })

mvOpenCommand :: Lens' MailView (HB.Widget Name PurebredEvent)
mvOpenCommand = lens _mvOpenCommand (\mv hs -> mv { _mvOpenCommand = hs })

mvPipeCommand :: Lens' MailView (E.Editor T.Text Name)
mvPipeCommand = lens _mvPipeCommand (\mv hs -> mv { _mvPipeCommand = hs })

mvFindWordEditor :: Lens' MailView (E.Editor T.Text Name)
mvFindWordEditor = lens _mvFindWordEditor (\mv hs -> mv { _mvFindWordEditor = hs })

mvSearchIndex :: Lens' MailView Int
mvSearchIndex = lens _mvSearchIndex (\mv i -> mv { _mvSearchIndex = i })

mvMatchInfo :: Lens' MailView MatchInfo
mvMatchInfo = lens _mvMatchInfo (\mv i -> mv { _mvMatchInfo = i })

mvBody :: Lens' MailView BodyPresentation
mvBody = lens _mvBody (\mv hs -> mv { _mvBody = hs })

data ConfirmDraft
  = Keep
  | Discard
  deriving (Show)

-- | Unparsed editor values, including unfinished addresses, for draft saving.
data RawHeaders = RawHeaders
    { _rhFrom :: T.Text
    , _rhTo :: T.Text
    , _rhCc :: T.Text
    , _rhBcc :: T.Text
    , _rhSubject :: T.Text
    }

rhFrom :: Lens' RawHeaders T.Text
rhFrom = lens _rhFrom (\h x -> h { _rhFrom = x })

rhTo :: Lens' RawHeaders T.Text
rhTo = lens _rhTo (\h x -> h { _rhTo = x })

rhCc :: Lens' RawHeaders T.Text
rhCc = lens _rhCc (\h x -> h { _rhCc = x })

rhBcc :: Lens' RawHeaders T.Text
rhBcc = lens _rhBcc (\h x -> h { _rhBcc = x })

rhSubject :: Lens' RawHeaders T.Text
rhSubject = lens _rhSubject (\h x -> h { _rhSubject = x })

-- | Parsed address fields and subject for mail composition.
data ValidatedHeaders = ValidatedHeaders
    { _vhFrom :: [Mailbox]
    , _vhTo :: [Address]
    , _vhCc :: [Address]
    , _vhBcc :: [Address]
    , _vhSubject :: T.Text
    }

vhFrom :: Lens' ValidatedHeaders [Mailbox]
vhFrom = lens _vhFrom (\h x -> h { _vhFrom = x })

vhTo :: Lens' ValidatedHeaders [Address]
vhTo = lens _vhTo (\h x -> h { _vhTo = x })

vhCc :: Lens' ValidatedHeaders [Address]
vhCc = lens _vhCc (\h x -> h { _vhCc = x })

vhBcc :: Lens' ValidatedHeaders [Address]
vhBcc = lens _vhBcc (\h x -> h { _vhBcc = x })

vhSubject :: Lens' ValidatedHeaders T.Text
vhSubject = lens _vhSubject (\h x -> h { _vhSubject = x })

data ComposeIntent
  = NewMail
  | Forward
  | Reply ReplyMode B.ByteString
  -- ^ Reply mode and the original message ID, without angle brackets.

iReply :: Prism' ComposeIntent (ReplyMode, B.ByteString)
iReply = prism' (uncurry Reply) $ \intent ->
  case intent of
    Reply mode messageId -> Just (mode, messageId)
    _ -> Nothing

data ComposeLifecycle = Idle | Active
  deriving stock (Eq, Show)

data Compose = Compose
    { _cFrom :: StatefulEditor T.Text Name
    , _cTo :: StatefulEditor T.Text Name
    , _cCc :: StatefulEditor T.Text Name
    , _cBcc :: StatefulEditor T.Text Name
    , _cSubject :: StatefulEditor T.Text Name
    , _cAttachments :: L.List Name MIMEMessage
    , _cKeepDraft :: Dialog ConfirmDraft Name
    , _cIntent :: ComposeIntent
    , _cLifecycle :: ComposeLifecycle
    , _cHeaders :: Headers -- ^ Threading headers stored independently of MIME parts.
    , _cDraftFilePath :: Maybe FilePath -- ^ Path of the recoverable backing draft, if one exists.
    }

cFrom :: Lens' Compose (StatefulEditor T.Text Name)
cFrom = lens _cFrom (\c x -> c { _cFrom = x })

cTo :: Lens' Compose (StatefulEditor T.Text Name)
cTo = lens _cTo (\c x -> c { _cTo = x })

cCc :: Lens' Compose (StatefulEditor T.Text Name)
cCc = lens _cCc (\c x -> c { _cCc = x })

cBcc :: Lens' Compose (StatefulEditor T.Text Name)
cBcc = lens _cBcc (\c x -> c { _cBcc = x })

cSubject :: Lens' Compose (StatefulEditor T.Text Name)
cSubject = lens _cSubject (\c x -> c { _cSubject = x })

cAttachments :: Lens' Compose (L.List Name MIMEMessage)
cAttachments = lens _cAttachments (\c x -> c { _cAttachments = x })

cKeepDraft :: Lens' Compose (Dialog ConfirmDraft Name)
cKeepDraft = lens _cKeepDraft (\c x -> c { _cKeepDraft = x })

cIntent :: Lens' Compose ComposeIntent
cIntent = lens _cIntent (\c x -> c { _cIntent = x })

cLifecycle :: Lens' Compose ComposeLifecycle
cLifecycle = lens _cLifecycle (\c x -> c { _cLifecycle = x })

cHeaders :: Lens' Compose Headers
cHeaders = lens _cHeaders (\c x -> c { _cHeaders = x })

cDraftFilePath :: Lens' Compose (Maybe FilePath)
cDraftFilePath = lens _cDraftFilePath (\c x -> c { _cDraftFilePath = x })

data NotmuchSettings =
  NotmuchSettings
    { _nmSearch :: T.Text -- ^ The default query used on startup.
    , _nmDatabase :: FilePath -- ^ The 'FilePath' to the database.
    , _nmDraftFolder :: String
    -- ^ Single draft folder name beneath the mail root, without path separators.
    -- Defaults to @Drafts@.
    , _nmThreadLoadStrategy :: ThreadLoadStrategy
    -- ^ Whether thread search results are eager or lazily chunked.
    , _nmThreadSort :: Sort
    -- ^ Ordering of thread search results. Defaults to 'SortNewestFirst'.
    , _nmNewTag :: Tag -- ^ The 'Tag' indicating a new mail or thread.
    , _nmDraftTag :: Tag -- ^ The 'Tag' to attach mails during composition when saved as drafts.
    , _nmSentTag :: Tag -- ^ The 'Tag' to attach to mails once successfully sent.
    , _nmRepliedTag :: Tag -- ^ The 'Tag' for original messages that have been successfully replied to.
    , _nmHasNewMailSearch :: T.Text -- ^ Search carried out by Purebred to determine the number of new mail.
    , _nmHasNewMailCheckDelay :: Maybe Delay
    -- ^ The interval in which Purebred queries for new mail. Set to 'Nothing' to disable
    -- the check.
    }
  deriving (Generic)

instance NFData NotmuchSettings where
  -- Notmuch.Sort has no NFData instance; force its enumeration value instead.
  rnf nm = rnf
    ( _nmSearch nm
    , _nmDatabase nm
    , _nmDraftFolder nm
    , _nmThreadLoadStrategy nm
    , fromEnum (_nmThreadSort nm)
    , (_nmNewTag nm, _nmDraftTag nm, _nmSentTag nm, _nmRepliedTag nm)
    , _nmHasNewMailSearch nm
    , _nmHasNewMailCheckDelay nm
    )

data ThreadLoadStrategy
  = Eager -- ^ Load the complete stable result before showing it.
  | Lazy  -- ^ Load 128-thread chunks from a retained read-only cursor.
  deriving (Eq, Generic, NFData, Show)

nmSearch :: Lens' NotmuchSettings T.Text
nmSearch = lens _nmSearch (\nm x -> nm { _nmSearch = x })

nmDatabase :: Lens' NotmuchSettings FilePath
nmDatabase = lens _nmDatabase (\nm x -> nm { _nmDatabase = x })

nmDraftFolder :: Lens' NotmuchSettings String
nmDraftFolder = lens _nmDraftFolder (\nm x -> nm { _nmDraftFolder = x })

nmThreadLoadStrategy :: Lens' NotmuchSettings ThreadLoadStrategy
nmThreadLoadStrategy =
  lens _nmThreadLoadStrategy (\nm x -> nm { _nmThreadLoadStrategy = x })

nmThreadSort :: Lens' NotmuchSettings Sort
nmThreadSort = lens _nmThreadSort (\nm x -> nm { _nmThreadSort = x })

nmNewTag :: Lens' NotmuchSettings Tag
nmNewTag = lens _nmNewTag (\nm x -> nm { _nmNewTag = x })

nmDraftTag :: Lens' NotmuchSettings Tag
nmDraftTag = lens _nmDraftTag (\nm x -> nm { _nmDraftTag = x })

nmSentTag :: Lens' NotmuchSettings Tag
nmSentTag = lens _nmSentTag (\nm x -> nm { _nmSentTag = x })

nmRepliedTag :: Lens' NotmuchSettings Tag
nmRepliedTag = lens _nmRepliedTag (\nm x -> nm { _nmRepliedTag = x })

nmHasNewMailSearch :: Lens' NotmuchSettings T.Text
nmHasNewMailSearch = lens _nmHasNewMailSearch (\nm x -> nm { _nmHasNewMailSearch = x })

nmHasNewMailCheckDelay :: Lens' NotmuchSettings (Maybe Delay)
nmHasNewMailCheckDelay = lens _nmHasNewMailCheckDelay (\nm x -> nm { _nmHasNewMailCheckDelay = x })

data FileBrowserSettings = FileBrowserSettings
  { _fbKeybindings :: [Keybinding 'FileBrowser 'ListOfFiles]
  , _fbSearchPathKeybindings :: [Keybinding 'FileBrowser 'ManageFileBrowserSearchPath]
  , _fbHomePath :: FilePath
  }
  deriving (Generic, NFData)

fbKeybindings :: Lens' FileBrowserSettings [Keybinding 'FileBrowser 'ListOfFiles]
fbKeybindings = lens _fbKeybindings (\cv x -> cv { _fbKeybindings = x })

fbSearchPathKeybindings :: Lens' FileBrowserSettings [Keybinding 'FileBrowser 'ManageFileBrowserSearchPath]
fbSearchPathKeybindings = lens _fbSearchPathKeybindings (\cv x -> cv { _fbSearchPathKeybindings = x})

fbHomePath :: Lens' FileBrowserSettings FilePath
fbHomePath = lens _fbHomePath (\s a -> s { _fbHomePath = a })

data Delay
  = Seconds Int
  | Minutes Int
  deriving (Generic, NFData)

type UserConfiguration = Configuration

data Configuration = Configuration
    { _confTheme :: AttrMap
    , _confNotmuch :: NotmuchSettings
    , _confEditor :: FilePath
    , _confMailView :: MailViewSettings
    , _confIndexView :: IndexViewSettings
    , _confComposeView :: ComposeViewSettings
    , _confHelpView :: HelpViewSettings
    , _confDefaultView :: ViewName
    , _confFileBrowserView :: FileBrowserSettings
    , _confCharsets :: CharsetLookup
    , _confPlugins :: [PluginDict]
    , _confAddressBook :: [AddressBook]
    , _confHaskeline :: HaskelineSettings
    }
    deriving (Generic, NFData)

confTheme :: Lens' Configuration AttrMap
confTheme = lens _confTheme (\c x -> c { _confTheme = x })

confEditor :: Lens' Configuration FilePath
confEditor = lens _confEditor (\conf x -> conf { _confEditor = x })

confNotmuch :: Lens' Configuration NotmuchSettings
confNotmuch = lens _confNotmuch (\conf x -> conf { _confNotmuch = x })

confMailView :: Lens' Configuration MailViewSettings
confMailView = lens _confMailView (\conf x -> conf { _confMailView = x })

confIndexView :: Lens' Configuration IndexViewSettings
confIndexView = lens _confIndexView (\conf x -> conf { _confIndexView = x })

confComposeView :: Lens' Configuration ComposeViewSettings
confComposeView = lens _confComposeView (\conf x -> conf { _confComposeView = x})

confHelpView :: Lens' Configuration HelpViewSettings
confHelpView = lens _confHelpView (\conf x -> conf { _confHelpView = x })

confDefaultView :: Lens' Configuration ViewName
confDefaultView = lens _confDefaultView (\conf x -> conf { _confDefaultView = x })

confFileBrowserView :: Lens' Configuration FileBrowserSettings
confFileBrowserView = lens _confFileBrowserView (\conf x -> conf { _confFileBrowserView = x })

confCharsets :: Lens' Configuration CharsetLookup
confCharsets = lens _confCharsets (\conf x -> conf { _confCharsets = x })

confPlugins :: Lens' Configuration [PluginDict]
confPlugins = lens _confPlugins (\conf x -> conf { _confPlugins = x })

confAddressBook :: Lens' Configuration [AddressBook]
confAddressBook = lens _confAddressBook (\conf x -> conf { _confAddressBook = x })

confHaskeline :: Lens' Configuration HaskelineSettings
confHaskeline = lens _confHaskeline (\c x -> c { _confHaskeline = x })

data HaskelineWidgetConfig = HaskelineWidgetConfig
  { _hwcAutoAddHistory :: Bool
  , _hwcHistoryFile    :: Maybe FilePath
  }
  deriving (Generic, NFData)

hwcAutoAddHistory :: Lens' HaskelineWidgetConfig Bool
hwcAutoAddHistory = lens _hwcAutoAddHistory (\hwc b -> hwc { _hwcAutoAddHistory = b})

hwcHistoryFile :: Lens' HaskelineWidgetConfig (Maybe FilePath)
hwcHistoryFile = lens _hwcHistoryFile (\hwc f -> hwc { _hwcHistoryFile = f })


data HaskelineSettings = HaskelineSettings
  { _hsSearchWidget :: HaskelineWidgetConfig
  , _hsOpenCommand :: HaskelineWidgetConfig
  }
    deriving (Generic, NFData)

hsSearchWidget :: Lens' HaskelineSettings HaskelineWidgetConfig
hsSearchWidget = lens _hsSearchWidget (\s x -> s { _hsSearchWidget = x })

hsOpenCommand :: Lens' HaskelineSettings HaskelineWidgetConfig
hsOpenCommand = lens _hsOpenCommand (\s x -> s { _hsOpenCommand = x })

data ComposeViewSettings = ComposeViewSettings
    { _cvFromKeybindings :: [Keybinding 'ComposeView 'ComposeFrom]
    , _cvToKeybindings :: [Keybinding 'ComposeView 'ComposeTo]
    , _cvCcKeybindings :: [Keybinding 'ComposeView 'ComposeCc]
    , _cvBccKeybindings :: [Keybinding 'ComposeView 'ComposeBcc]
    , _cvSubjectKeybindings :: [Keybinding 'ComposeView 'ComposeSubject]
    , _cvSendMailCmd :: B.Builder -> IO (Either Error ())
    , _cvListOfAttachmentsKeybindings :: [Keybinding 'ComposeView 'ComposeListOfAttachments]
    , _cvIdentities :: [Mailbox]
    , _cvConfirmKeybindings :: [Keybinding 'ComposeView 'ConfirmDialog]
    }
    deriving (Generic, NFData)

cvFromKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeFrom]
cvFromKeybindings = lens _cvFromKeybindings (\cv x -> cv { _cvFromKeybindings = x })

cvToKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeTo]
cvToKeybindings = lens _cvToKeybindings (\cv x -> cv { _cvToKeybindings = x })

cvCcKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeCc]
cvCcKeybindings = lens _cvCcKeybindings (\cv x -> cv { _cvCcKeybindings = x })

cvBccKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeBcc]
cvBccKeybindings = lens _cvBccKeybindings (\cv x -> cv { _cvBccKeybindings = x })

cvSubjectKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeSubject]
cvSubjectKeybindings = lens _cvSubjectKeybindings (\cv x -> cv { _cvSubjectKeybindings = x })

cvSendMailCmd :: Lens' ComposeViewSettings (B.Builder -> IO (Either Error ()))
cvSendMailCmd = lens _cvSendMailCmd (\cv x -> cv { _cvSendMailCmd = x })

cvListOfAttachmentsKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ComposeListOfAttachments]
cvListOfAttachmentsKeybindings = lens _cvListOfAttachmentsKeybindings (\cv x -> cv { _cvListOfAttachmentsKeybindings = x })

cvIdentities :: Lens' ComposeViewSettings [Mailbox]
cvIdentities = lens _cvIdentities (\cv x -> cv { _cvIdentities = x })

cvConfirmKeybindings :: Lens' ComposeViewSettings [Keybinding 'ComposeView 'ConfirmDialog]
cvConfirmKeybindings = lens _cvConfirmKeybindings (\cv x -> cv { _cvConfirmKeybindings = x })

newtype HelpViewSettings = HelpViewSettings
  { _hvKeybindings :: [Keybinding 'Help 'ScrollingHelpView]
  }
  deriving (Generic)
  deriving anyclass (NFData)

hvKeybindings :: Lens' HelpViewSettings [Keybinding 'Help 'ScrollingHelpView]
hvKeybindings f (HelpViewSettings a) = fmap (\a' -> HelpViewSettings a') (f a)

data IndexViewSettings = IndexViewSettings
    { _ivBrowseThreadsKeybindings :: [Keybinding 'Threads 'ListOfThreads]
    , _ivSearchThreadsKeybindings :: [Keybinding 'Threads 'SearchThreadsEditor]
    , _ivManageThreadTagsKeybindings :: [Keybinding 'Threads 'ManageThreadTagsEditor]
    , _ivFromKeybindings :: [Keybinding 'Threads 'ComposeFrom]
    , _ivToKeybindings :: [Keybinding 'Threads 'ComposeTo]
    , _ivSubjectKeybindings :: [Keybinding 'Threads 'ComposeSubject]
    , _ivTagReplacementMap :: M.Map T.Text T.Text
    }
    deriving (Generic, NFData)

ivBrowseThreadsKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'ListOfThreads]
ivBrowseThreadsKeybindings = lens _ivBrowseThreadsKeybindings (\s x -> s { _ivBrowseThreadsKeybindings = x })

ivSearchThreadsKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'SearchThreadsEditor]
ivSearchThreadsKeybindings = lens _ivSearchThreadsKeybindings (\s x -> s { _ivSearchThreadsKeybindings = x })

ivManageThreadTagsKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'ManageThreadTagsEditor]
ivManageThreadTagsKeybindings = lens _ivManageThreadTagsKeybindings (\s x -> s { _ivManageThreadTagsKeybindings = x })

ivFromKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'ComposeFrom]
ivFromKeybindings = lens _ivFromKeybindings (\s x -> s { _ivFromKeybindings = x })

ivToKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'ComposeTo]
ivToKeybindings = lens _ivToKeybindings (\s x -> s { _ivToKeybindings = x })

ivSubjectKeybindings :: Lens' IndexViewSettings [Keybinding 'Threads 'ComposeSubject]
ivSubjectKeybindings = lens _ivSubjectKeybindings (\s x -> s { _ivSubjectKeybindings = x })

ivTagReplacementMap :: Lens' IndexViewSettings (M.Map T.Text T.Text)
ivTagReplacementMap = lens _ivTagReplacementMap (\s x -> s { _ivTagReplacementMap = x })


data MailViewSettings = MailViewSettings
    { _mvIndexRows           :: Int
    , _mvTextWidth :: Int
    , _mvPreferredContentType :: ContentType
    , _mvHeadersToShow       :: CI.CI B.ByteString -> Bool
    , _mvKeybindings         :: [Keybinding 'ViewMail 'ScrollingMailView]
    , _mvManageMailTagsKeybindings :: [Keybinding 'ViewMail 'ManageMailTagsEditor]
    , _mvMailListOfAttachmentsKeybindings :: [Keybinding 'ViewMail 'MailListOfAttachments]
    , _mvOpenWithKeybindings :: [Keybinding 'ViewMail 'MailAttachmentOpenWithEditor]
    , _mvPipeToKeybindings :: [Keybinding 'ViewMail 'MailAttachmentPipeToEditor]
    , _mvFindWordEditorKeybindings :: [Keybinding 'ViewMail 'ScrollingMailViewFindWordEditor]
    , _mvMailcap :: [(ContentType -> Bool, MailcapHandler)]
    , _mvSaveToDiskKeybindings :: [Keybinding 'ViewMail 'SaveToDiskPathEditor]
    -- used for forwarding mails
    , _mvToKeybindings :: [Keybinding 'ViewMail 'ComposeTo]
    }
    deriving (Generic, NFData)

mvIndexRows :: Lens' MailViewSettings Int
mvIndexRows = lens _mvIndexRows (\mv x -> mv { _mvIndexRows = x })

mvTextWidth :: Lens' MailViewSettings Int
mvTextWidth = lens _mvTextWidth (\mv x -> mv { _mvTextWidth = x })

mvPreferredContentType :: Lens' MailViewSettings ContentType
mvPreferredContentType = lens _mvPreferredContentType (\mv x -> mv { _mvPreferredContentType = x })

mvHeadersToShow :: Getter MailViewSettings (CI.CI B.ByteString -> Bool)
mvHeadersToShow = lens _mvHeadersToShow (\mv x -> mv { _mvHeadersToShow = x })

mvKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'ScrollingMailView]
mvKeybindings = lens _mvKeybindings (\mv x -> mv { _mvKeybindings = x })

mvManageMailTagsKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'ManageMailTagsEditor]
mvManageMailTagsKeybindings = lens _mvManageMailTagsKeybindings (\mv x -> mv { _mvManageMailTagsKeybindings = x })

mvMailListOfAttachmentsKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'MailListOfAttachments]
mvMailListOfAttachmentsKeybindings = lens _mvMailListOfAttachmentsKeybindings (\s x -> s { _mvMailListOfAttachmentsKeybindings = x })

mvOpenWithKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'MailAttachmentOpenWithEditor]
mvOpenWithKeybindings = lens _mvOpenWithKeybindings (\s x -> s { _mvOpenWithKeybindings = x })

mvPipeToKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'MailAttachmentPipeToEditor]
mvPipeToKeybindings = lens _mvPipeToKeybindings (\s x -> s { _mvPipeToKeybindings = x })

mvFindWordEditorKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'ScrollingMailViewFindWordEditor]
mvFindWordEditorKeybindings = lens _mvFindWordEditorKeybindings (\s x -> s { _mvFindWordEditorKeybindings = x })

mvMailcap :: Lens' MailViewSettings [(ContentType -> Bool, MailcapHandler)]
mvMailcap = lens _mvMailcap (\s x -> s { _mvMailcap = x })

mvSaveToDiskKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'SaveToDiskPathEditor]
mvSaveToDiskKeybindings = lens _mvSaveToDiskKeybindings (\s x -> s { _mvSaveToDiskKeybindings = x })

mvToKeybindings :: Lens' MailViewSettings [Keybinding 'ViewMail 'ComposeTo]
mvToKeybindings = lens _mvToKeybindings (\s x -> s { _mvToKeybindings = x })

data FileSystemEntry
    = Directory String
    | File String
    deriving (Show,Ord,Eq)

fsEntryName :: Getter FileSystemEntry String
fsEntryName = let toName (Directory n) = n
                  toName (File n) = n
              in to toName

data FileBrowser = CreateFileBrowser
  { _fbEntries :: FB.FileBrowser Name
  , _fbSearchPath :: StatefulEditor FilePath Name
  }

fbEntries :: Lens' FileBrowser (FB.FileBrowser Name)
fbEntries = lens _fbEntries (\cv x -> cv { _fbEntries = x })

fbSearchPath :: Lens' FileBrowser (StatefulEditor FilePath Name)
fbSearchPath = lens _fbSearchPath (\c x -> c { _fbSearchPath = x})

-- | State needed to be kept for keeping track of
-- concurrent/asynchronous actions
data Async = Async
  { _aValidation :: Maybe ThreadId
  , _aAttachmentProcess :: Maybe (Async.Async ())
  , _aAttachmentGeneration :: Generation
  }

aValidation :: Lens' Async (Maybe ThreadId)
aValidation = lens _aValidation (\as x -> as { _aValidation = x })

aAttachmentProcess :: Lens' Async (Maybe (Async.Async ()))
aAttachmentProcess = lens _aAttachmentProcess (\as x -> as { _aAttachmentProcess = x })

aAttachmentGeneration :: Lens' Async Generation
aAttachmentGeneration = lens _aAttachmentGeneration (\as x -> as { _aAttachmentGeneration = x })

-- | HaskelineWidgets needed for AppState initialisation
data HaskelineWidgets = HaskelineWidgets
  { _hwSearch :: HB.Widget Name PurebredEvent
  , _hwOpenCommand :: HB.Widget Name PurebredEvent
  }

hwSearch :: Lens' HaskelineWidgets (HB.Widget Name PurebredEvent)
hwSearch = lens _hwSearch (\hw x -> hw { _hwSearch = x })

hwOpenCommand :: Lens' HaskelineWidgets (HB.Widget Name PurebredEvent)
hwOpenCommand = lens _hwOpenCommand (\hw x -> hw { _hwOpenCommand = x })

-- | The application state holding state to render widgets, error
-- management, as well as views and more.
--
data AppState = AppState
    { _asConfig :: Configuration
    , _bChan :: BChan PurebredEvent
    , _storageServer :: Purebred.Storage.Server.Server
    , _logSink :: LT.Text -> IO ()
    , _asThreadsView :: ThreadsView
    , _asMailView  :: MailView
    , _asCompose   :: Compose  -- ^ state to keep when user creates a new mail
    , _asUserMessage :: Maybe UserMessage
    , _asViews     :: ViewSettings -- ^ stores widget and focus information
    , _asFileBrowser :: FileBrowser
    , _asUndoStack :: UndoStack
    , _asLocalTime :: UTCTime
    , _asAsync :: Async
    , _asAboutVisible :: Bool
    }

asConfig :: Lens' AppState Configuration
asConfig = lens _asConfig (\appstate x -> appstate { _asConfig = x })

bChan :: Lens' AppState (BChan PurebredEvent)
bChan = lens _bChan (\s a -> s { _bChan = a })

storageServer :: Lens' AppState Purebred.Storage.Server.Server
storageServer = lens _storageServer (\s a -> s { _storageServer = a })

logSink :: Lens' AppState (LT.Text -> IO ())
logSink = lens _logSink (\s a -> s { _logSink = a })

asThreadsView :: Lens' AppState ThreadsView
asThreadsView = lens _asThreadsView (\appstate x -> appstate { _asThreadsView = x })

asMailView :: Lens' AppState MailView
asMailView = lens _asMailView (\appstate x -> appstate { _asMailView = x })

asCompose :: Lens' AppState Compose
asCompose = lens _asCompose (\appstate x -> appstate { _asCompose = x })

asUserMessage :: Lens' AppState (Maybe UserMessage)
asUserMessage = lens _asUserMessage (\appstate x -> appstate { _asUserMessage = x })

asViews :: Lens' AppState ViewSettings
asViews = lens _asViews (\appstate x -> appstate { _asViews = x })

asFileBrowser :: Lens' AppState FileBrowser
asFileBrowser = lens _asFileBrowser (\as x -> as { _asFileBrowser = x })

asUndoStack :: Lens' AppState UndoStack
asUndoStack = lens _asUndoStack (\as x -> as { _asUndoStack = x })

asLocalTime :: Lens' AppState UTCTime
asLocalTime = lens _asLocalTime (\as x -> as { _asLocalTime = x })

asAsync :: Lens' AppState Async
asAsync = lens _asAsync (\as x -> as { _asAsync = x })

asAboutVisible :: Lens' AppState Bool
asAboutVisible = lens _asAboutVisible (\s x -> s { _asAboutVisible = x })

data Action (v :: ViewName) (ctx :: Name) a = Action
    { _aDescription :: [T.Text]
    -- ^ sequential list of things that the action does
    , _aAction :: EventM Name AppState a
    }

instance NFData (Action v ctx a) where
  rnf (Action desc m) = Action (force desc) m `seq` ()

instance Functor (Action v ctx) where
  fmap f (Action desc go) = Action desc (fmap f go)

instance Applicative (Action v ctx) where
  pure a = Action [] (pure a)
  Action desc1 f <*> Action desc2 a = Action (desc1 <> desc2) (f <*> a)

aAction :: Getter (Action v ctx a) (EventM Name AppState a)
aAction = to (\(Action _ b) -> b)

aDescription :: Getter (Action v ctx a) [T.Text]
aDescription = to (\(Action a _ ) -> a)


data Keybinding (v :: ViewName) (ctx :: Name) = Keybinding
    { _kbEvent :: Vty.Event
    , _kbAction :: Action v ctx ()
    } deriving (Generic, NFData)

instance Eq (Keybinding v ctx) where
  (==) (Keybinding a _) (Keybinding b _) = a == b
  (/=) (Keybinding a _) (Keybinding b _) = a /= b

kbEvent :: Getter (Keybinding v ctx) Vty.Event
kbEvent = to (\(Keybinding b _) -> b)

kbAction :: Getter (Keybinding v ctx) (Action v ctx ())
kbAction = to (\(Keybinding _ c) -> c)

-- | An email from the notmuch database represented in Purebred.
data NotmuchMail = NotmuchMail
    { _mailSubject :: T.Text
    , _mailFrom :: T.Text
    , _mailDate :: UTCTime
    , _mailTags :: [Tag]
    , _mailId :: B.ByteString
    , _mailThreadId :: B.ByteString
    } deriving (Show, Eq)

mailSubject :: Lens' NotmuchMail T.Text
mailSubject = lens _mailSubject (\m s -> m { _mailSubject = s })

mailFrom :: Lens' NotmuchMail T.Text
mailFrom = lens _mailFrom (\m f -> m { _mailFrom = f })

mailDate :: Lens' NotmuchMail UTCTime
mailDate = lens _mailDate (\m d -> m { _mailDate = d })

mailTags :: Lens' NotmuchMail [Tag]
mailTags = lens _mailTags (\m t -> m { _mailTags = t })

mailId :: Lens' NotmuchMail B.ByteString
mailId = lens _mailId (\m i -> m { _mailId = i })

mailThreadId :: Lens' NotmuchMail B.ByteString
mailThreadId = lens _mailThreadId (\m i -> m { _mailThreadId = i })
-- | A thread of mails from the notmuch database represented in Purebred.
data NotmuchThread = NotmuchThread
    { _thSubject :: T.Text
    , _thAuthors :: [T.Text]
    , _thDate :: UTCTime
    , _thTags :: [Tag]
    , _thReplies :: Int
    , _thId :: B.ByteString
    } deriving (Show, Eq)

thSubject :: Lens' NotmuchThread T.Text
thSubject = lens _thSubject (\m s -> m { _thSubject = s })

thAuthors :: Lens' NotmuchThread [T.Text]
thAuthors = lens _thAuthors (\m f -> m { _thAuthors = f })

thDate :: Lens' NotmuchThread UTCTime
thDate = lens _thDate (\m d -> m { _thDate = d })

thTags :: Lens' NotmuchThread [Tag]
thTags = lens _thTags (\m t -> m { _thTags = t })

thReplies :: Lens' NotmuchThread Int
thReplies = lens _thReplies (\m t -> m { _thReplies = t })

thId :: Lens' NotmuchThread B.ByteString
thId = lens _thId (\m t -> m { _thId = t })

-- | Tag operations
data TagOp = RemoveTag Tag | AddTag Tag | ResetTags
  deriving (Eq, Show)

data MailTagSnapshot = MailTagSnapshot
  { snapshotMailId :: !B.ByteString
  , snapshotThreadId :: !B.ByteString
  , snapshotTags :: ![Tag]
  }
  deriving (Show)

data Undoable
  = UndoMailTags
    { undoBefore :: [MailTagSnapshot]
    , undoAfter :: [MailTagSnapshot]
    }
  deriving (Show)

data UndoStack = UndoStack
  { _usUndo :: [Undoable]
  , _usRedo :: [Undoable]
  }

usUndo :: Lens' UndoStack [Undoable]
usUndo = lens _usUndo (\us t -> us { _usUndo = t })

usRedo :: Lens' UndoStack [Undoable]
usRedo = lens _usRedo (\us t -> us { _usRedo = t })
