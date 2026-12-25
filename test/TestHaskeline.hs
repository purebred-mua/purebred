{-# LANGUAGE OverloadedStrings #-}

module TestHaskeline (tests) where

import qualified Brick.BChan as BC
import qualified Brick.Haskeline as HB
import Control.Concurrent (putMVar)
import Control.Monad (unless)
import qualified Graphics.Vty as V
import System.Console.Haskeline (Settings, defaultSettings)
import System.Console.Haskeline.Internal (Layout(..), stringToGraphemes)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Purebred.Types

tests :: TestTree
tests = testGroup "Haskeline editor"
  [ testGroup "cursor columns"
      [ testCase label $ do
          events <- BC.newBChan 1
          w <- HB.newWidget events SearchThreadsEditor text
            :: IO (HB.Widget Name PurebredEvent)
          HB.cursorPosition w @?= (0, columns)
          HB.contents w @?= text
      | (label, text, columns) <-
          [ ("ASCII", "abc", 3)
          , ("wide character", "\x754c", 2)
          , ("combining mark", "e\x0301", 1)
          , ("wide character with combining mark", "\x754c\x0301", 2)
          , ("mixed widths", "ae\x0301\x754c", 4)
          , ("supplementary wide character", "\x20000", 2)
          ]
      ]
  , testGroup "cell-aware layout"
      [ testCase label $ do
          let line = (stringToGraphemes pre, stringToGraphemes suff)
              actual@(visible, cursor) = HB.layoutLine width line
          actual @?= expected
          assertBool "visible text fits in the viewport" $
            V.safeWcswidth visible <= max 0 width
          assertBool "cursor is inside the viewport" $
            cursor >= 0 && (width <= 0 || cursor < width)
      | (label, width, pre, suff, expected) <-
          [ ("ASCII scrolling", 4, "abcdef", "", ("def", 3))
          , ("wide cursor", 3, "\x754c", "", ("\x754c", 2))
          , ("wide cursor at the edge", 2, "\x754c", "", ("", 0))
          , ("one-cell viewport", 1, "\x754c", "", ("", 0))
          , ("empty viewport", 0, "\x754c", "", ("", 0))
          , ("negative width", -1, "\x754c", "", ("", 0))
          , ("combining cursor", 2, "e\x0301", "", ("e\x0301", 1))
          , ("left crop removes the whole combining grapheme",
              4, "e\x0301xyz", "", ("xyz", 3))
          , ("left crop skips both cells of a wide grapheme",
              4, "\x754c\&ab", "", ("ab", 2))
          , ("mixed-width scrolling",
              4, "a\x754c\&bc", "", ("bc", 2))
          , ("text on both sides of the cursor",
              4, "\x754c", "ab", ("\x754c\&ab", 2))
          , ("right crop omits a wide grapheme that does not fit",
              2, "a", "\x754c\&b", ("a", 1))
          , ("right crop retains combining marks",
              1, "", "e\x0301x", ("e\x0301", 0))
          , ("right crop retains a wide grapheme and its combining mark",
              2, "", "\x754c\x0301x", ("\x754c\x0301", 0))
          , ("left crop retains a wide grapheme and its combining mark",
              4, "a\x754c\x0301", "", ("a\x754c\x0301", 3))
          , ("cursor at the start", 3, "", "\x754c\&ab", ("\x754c\&a", 0))
          , ("empty line", 1, "", "", ("", 0))
          ]
      ]
  , testCase "replacement is literal and independent of cursor position" $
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
        keys w (map (key . V.KChar) " discarded")
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:inbox")
        HB.clearLine w
        keys w (map (key . V.KChar) "tag:sent")
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
        keys w (map (key . V.KChar) " discarded")
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
  , testCase "clear replaces both the buffer and its cancellation baseline" $
      withWidget 8 $ \w events -> do
        HB.clearLine w
        keys w (map (key . V.KChar) "discarded")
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
        keys w [key V.KUp]
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:sent")
  , testCase "queued replacements precede subsequent user input" $
      withWidget 64 $ \w events -> do
        HB.setLine "first" w
        HB.setLine "second" w
        keys w (map (key . V.KChar) " suffix")
        HB.submitLine w
        nextSubmission events >>= (@?= "second suffix")
  , testCase "pasted text after a zero-width joiner survives submission" $
      withWidget 64 $ \w events -> do
        HB.clearLine w
        HB.queueEvent (V.EvPaste "before\226\128\141after") w
        HB.submitLine w
        nextSubmission events >>= (@?= "beforeafter")
  , testCase "acceptance commits before queued cancellation" $
      withWidget 1 $ \w events -> do
        keys w (map (key . V.KChar) " accepted")
        HB.submitLine w
        submission <- nextProposal events
        HB.cancelLine w
        HB.submitLine w
        HB.acceptSubmission submission
        nextSubmission events >>= (@?= "tag:inbox accepted")
  , testCase "rejection preserves the previous cancellation baseline" $
      withWidget 1 $ \w events -> do
        keys w (map (key . V.KChar) " rejected")
        HB.submitLine w
        submission <- nextProposal events
        HB.cancelLine w
        HB.submitLine w
        HB.rejectSubmission submission
        nextSubmission events >>= (@?= "tag:inbox")
  , testCase "input queued during acknowledgement is preserved" $
      withWidget 1 $ \w events -> do
        HB.submitLine w
        submission <- nextProposal events
        keys w (map (key . V.KChar) " queued")
        HB.submitLine w
        HB.acceptSubmission submission
        nextSubmission events >>= (@?= "tag:inbox queued")
  , testCase "the first acknowledgement wins without blocking" $
      withWidget 1 $ \w events -> do
        keys w (map (key . V.KChar) " accepted")
        HB.submitLine w
        submission <- nextProposal events
        HB.acceptSubmission submission
        HB.rejectSubmission submission
        HB.cancelLine w
        HB.submitLine w
        nextSubmission events >>= (@?= "tag:inbox accepted")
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

keys :: HB.Widget Name PurebredEvent -> [V.Event] -> IO ()
keys w = mapM_ (`HB.queueEvent` w)

key :: V.Key -> V.Event
key k = V.EvKey k []

control :: Char -> V.Event
control c = V.EvKey (V.KChar c) [V.MCtrl]

nextSubmission :: BC.BChan PurebredEvent -> IO String
nextSubmission events = do
  submission <- nextProposal events
  HB.acceptSubmission submission
  pure (HB.submittedLine submission)

nextProposal :: BC.BChan PurebredEvent -> IO HB.Submission
nextProposal events = do
  event <- BC.readBChan events
  case event of
    FromHBWidget (HB.MkToBrick _ _ _ (HB.LineSubmitted submission)) -> pure submission
    FromHBWidget (HB.MkToBrick _ _ _ (HB.LayoutRequest reply)) -> do
      putMVar reply (Just (Layout 80 1))
      nextProposal events
    _ -> nextProposal events
