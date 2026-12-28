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

{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (forM_)
import Data.Maybe (fromMaybe)
import qualified System.Environment as Env
import System.Environment (lookupEnv)
import System.Directory (removeDirectoryRecursive)
import System.Exit (die)
import System.Directory (findExecutable)
import Test.Tasty (defaultMain)
import Test.Tasty.Tmux

import UAT.AddressBook (testAddressBookExpansion)
import UAT.Attachments
  ( testForwardsMailSuccessfully
  , testSavesEntitySuccessfully
  , testPipeEntitiesSuccessfully
  , testOpenEntitiesSuccessfully
  , testAttachmentViewerExits
  , testMailcapViewerCanBeClosed
  , testOpenCommandDoesNotKillPurebred
  )
import UAT.Composition
  ( testAbortsCompositionIfEditorExits
  , testReloadsThreadListAfterReply
  , testCursorPositionedEndOnReply
  , testShowsInvalidCompositionInput
  , testRejectsInvalidCompositionInputOnEnter
  , testRejectsInvalidGatheredInputOnEnter
  , testDiscardsMail
  , testKeepDraftMail
  , testKeepDraftPreservesCompositionOnFailure
  , testKeepDraftPreservesInvalidAddresses
  , testKeepDraftPreservesUnicodeAddresses
  , testDraftSurvivesCrashAndReediting
  , testResumedDraftSurvivesFailedSend
  , testResumedDraftSurvivesFailedSave
  , testDiscardsResumedDraft
  , testDraftPathDisplay
  , testConfiguredDraftFolder
  , testEditingMailHeaders
  , testEditAsNewDecodesNonASCIIHeaders
  , testEditAsNewDecodingFailureStaysInMailView
  , testInboxEditAsNew
  , testRepliesToMailSuccessfully
  , testReplyPreservesThreadingHeaders
  , testReplyPreservesThreadingHeadersWithAttachment
  , testReplyMarksOriginalRepliedAfterSend
  , testReplyDraftMarksOriginalRepliedAfterSend
  , testReplyTagPreservesChangesAndSupportsUndoRedo
  , testFromAddressIsProperlyReset
  , testUserCanAbortMailComposition
  , testSendMail
  , testSendAllowsRecipientOnlyMessages
  , testSendRejectsInvalidAddresses
  , testSendFailureHandling
  , testReplyRendersNonASCIIHeadersCorrectly
  , testGroupReply
  , testSenderAttachmentReply
  , testEditorPaste
  )
import UAT.Configuration
  ( testConfig
  , testFileBrowserInvalidPath
  , testAddAttachments
  , testRejectsDraftFolderPaths
  )
import UAT.Mail
  ( testAutoview
  , testConfirmDialogResets
  , testMailBoundaryNavigationPreservesScroll
  , testSubstringMatchesAreCleared
  , testSubstringSearchInMailBody
  , testShowsNewMail
  , testShowsMailEntities
  , testHelp
  , testShowsAndClearsError
  , testCanToggleHeaders
  , testUserViewsMailSuccessfully
  )
import UAT.Navigation
  ( testUserCanMoveBetweenThreads
  , testCanJumpToFirstListItem
  , testUserCanManipulateNMQuery
  , testUserCanSwitchBackToIndex
  , testStatusbarContext
  , testThreadSortStatus
  , testCycleThreadSort
  , testReadingProgress
  , testAboutDialog
  , testAboutDialogSmallTerminal
  )
import UAT.Search
  ( testCancelPendingSearch
  , testReplacePendingSearch
  , testSearchRelated
  , testHaskelinePaste
  , testThreadListPaste
  )
import UAT.Tags
  ( testAbortedEditsResetState
  , testBulkActionsOnMailsByInput
  , testBulkActionsOnThreadsByInput
  , testBulkActionsOnThreadsByKeybinding
  , testUpdatesReadState
  , testManageTagsOnMails
  , testManageTagsOnThreads
  , testMarkedScope
  , testShowsInvalidTaggingInput
  , testRejectsInvalidTaggingInputOnEnter
  , testSetsMailToRead
  )
import UAT.UndoRedo (testUndoRedo)
import UAT.Common
  ( GlobalEnv(..)
  , mkTempDir
  , precompileConfig
  , setUpPurebredConfig
  )

main :: IO ()
main = do
  forM_ ["purebred", "elinks"] $ \prog ->
    findExecutable prog >>= maybe (die $ "missing program: " <> prog) (\_ -> pure ())

  Env.setEnv tastyNumThreadsEnv . fromMaybe "20" =<< lookupEnv tastyNumThreadsEnv
  defaultMain $ testTmux pre post tests
  where
    tastyNumThreadsEnv = "TASTY_NUM_THREADS"

    pre = do
      dir <- mkTempDir
      setUpPurebredConfig dir
      precompileConfig dir
      pure (GlobalEnv dir)

    post (GlobalEnv dir) =
      removeDirectoryRecursive dir

    tests =
      [ testUserViewsMailSuccessfully
      , testStatusbarContext
      , testThreadSortStatus "SortOldestFirst" "oldest"
      , testThreadSortStatus "SortMessageId" "message ID"
      , testThreadSortStatus "SortUnsorted" "unsorted"
      , testCycleThreadSort
      , testReadingProgress
      , testAboutDialog
      , testAboutDialogSmallTerminal
      , testMailBoundaryNavigationPreservesScroll
      , testUserCanManipulateNMQuery
      , testUserCanSwitchBackToIndex
      , testUserCanAbortMailComposition
      , testSendMail
      , testSendFailureHandling
      , testCanToggleHeaders
      , testSetsMailToRead
      , testShowsAndClearsError
      , testHelp
      , testManageTagsOnMails
      , testManageTagsOnThreads
      , testMarkedScope
      , testConfig
      , testUpdatesReadState
      , testCanJumpToFirstListItem
      , testAddAttachments
      , testFileBrowserInvalidPath
      , testFromAddressIsProperlyReset
      , testRepliesToMailSuccessfully
      , testReplyPreservesThreadingHeaders
      , testReplyPreservesThreadingHeadersWithAttachment
      , testReplyMarksOriginalRepliedAfterSend
      , testReplyDraftMarksOriginalRepliedAfterSend
      , testReplyTagPreservesChangesAndSupportsUndoRedo
      , testUserCanMoveBetweenThreads
      , testShowsMailEntities
      , testOpenCommandDoesNotKillPurebred
      , testOpenEntitiesSuccessfully
      , testAttachmentViewerExits
      , testMailcapViewerCanBeClosed
      , testPipeEntitiesSuccessfully
      , testEditingMailHeaders
      , testEditAsNewDecodesNonASCIIHeaders
      , testEditAsNewDecodingFailureStaysInMailView
      , testShowsInvalidCompositionInput
      , testRejectsInvalidGatheredInputOnEnter
      , testShowsInvalidTaggingInput
      , testKeepDraftMail
      , testKeepDraftPreservesCompositionOnFailure
      , testKeepDraftPreservesInvalidAddresses
      , testKeepDraftPreservesUnicodeAddresses
      , testDraftSurvivesCrashAndReediting
      , testResumedDraftSurvivesFailedSend
      , testResumedDraftSurvivesFailedSave
      , testDiscardsResumedDraft
      , testDraftPathDisplay
      , testConfiguredDraftFolder
      , testRejectsDraftFolderPaths
      , testDiscardsMail
      , testShowsNewMail
      , testConfirmDialogResets
      , testCursorPositionedEndOnReply
      , testSubstringSearchInMailBody
      , testSubstringMatchesAreCleared
      , testAutoview
      , testSavesEntitySuccessfully
      , testForwardsMailSuccessfully
      , testBulkActionsOnThreadsByKeybinding
      , testBulkActionsOnThreadsByInput
      , testBulkActionsOnMailsByInput
      , testAbortedEditsResetState
      , testReloadsThreadListAfterReply
      , testAbortsCompositionIfEditorExits
      , testSearchRelated
      , testCancelPendingSearch
      , testReplacePendingSearch
      , testHaskelinePaste
      , testThreadListPaste
      , testEditorPaste
      , testReplyRendersNonASCIIHeadersCorrectly
      , testGroupReply
      , testSenderAttachmentReply
      , testAddressBookExpansion
      , testUndoRedo
      ]
      <> testRejectsInvalidCompositionInputOnEnter
      <> testRejectsInvalidTaggingInputOnEnter
      <> testSendRejectsInvalidAddresses
      <> testSendAllowsRecipientOnlyMessages
      <> testInboxEditAsNew
