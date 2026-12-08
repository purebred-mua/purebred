{-# LANGUAGE OverloadedStrings #-}

module TestHaskeline (tests) where

import qualified Brick.BChan as BC
import qualified Brick.Haskeline as HB
import Control.Concurrent (putMVar)
import Control.Concurrent.STM (atomically, writeTChan)
import Control.Lens (view)
import Control.Monad (unless)
import System.Console.Haskeline (Settings, defaultSettings)
import System.Console.Haskeline.Internal
  ( BaseKey(..), Event(..), Layout(..), Key, simpleKey, setControlBits )
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Purebred.Types

tests :: TestTree
tests = testGroup "Haskeline editor"
  [ testCase "replacement is literal and independent of cursor position" $
      withWidget 8 $ \w events -> do
        keys w [control 'a']
        HB.setLine "from:sender@example.org" w
        HB.submitLine w
        nextSubmission events >>= (@?= "from:sender@example.org")
        HB.setLine "literal\ttext" w
        HB.submitLine w
        nextSubmission events >>= (@?= "literal\ttext")
  , testCase "cancel restores the accepted query, not an empty line" $
      withWidget 8 $ \w events -> do
        keys w (map (simpleKey . KeyChar) " discarded")
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:inbox")
        HB.clearLine w
        keys w (map (simpleKey . KeyChar) "tag:sent")
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
        keys w (map (simpleKey . KeyChar) " discarded")
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
  , testCase "clear replaces both the buffer and its cancellation baseline" $
      withWidget 8 $ \w events -> do
        HB.clearLine w
        keys w (map (simpleKey . KeyChar) "discarded")
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "")
  , testCase "submission never waits for the bounded Brick channel" $
      withWidget 1 $ \w events -> do
        -- No event consumer is running yet, including for layout requests.
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:inbox")
  , testCase "replacement and cancellation preserve submitted history" $
      withWidget 8 $ \w events -> do
        HB.setLine "tag:sent" w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
        HB.clearLine w
        HB.cancelLine w
        keys w [simpleKey UpKey]
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
  , testCase "queued replacements precede subsequent user input" $
      withWidget 64 $ \w events -> do
        HB.setLine "first" w
        HB.setLine "second" w
        keys w (map (simpleKey . KeyChar) " suffix")
        HB.submitLine w
        nextSubmission events >>= (@?= "second suffix")
  ]

withWidget
  :: Int
  -> (HB.Widget Name PurebredEvent -> BC.BChan PurebredEvent -> IO ())
  -> IO ()
withWidget capacity action = do
  completed <- timeout 5000000 $ do
    events <- BC.newBChan capacity
    HB.withHaskeline events SearchThreadsEditor "tag:inbox"
      (defaultSettings :: Settings IO) $ \w -> action w events
  unless (completed == Just ()) $
    assertFailure "Haskeline operation timed out"

keys :: HB.Widget Name PurebredEvent -> [Key] -> IO ()
keys w = atomically . writeTChan (HB.fromBrickChan (view HB.configL w)) . KeyInput

control :: Char -> Key
control = simpleKey . KeyChar . setControlBits

nextSubmission :: BC.BChan PurebredEvent -> IO String
nextSubmission events = do
  event <- BC.readBChan events
  case event of
    FromHBWidget (HB.MkToBrick _ _ (HB.LineSubmitted s)) -> pure s
    FromHBWidget (HB.MkToBrick _ _ (HB.LayoutRequest reply)) -> do
      putMVar reply (Just (Layout 80 1))
      nextSubmission events
    _ -> nextSubmission events
