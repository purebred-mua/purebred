-- copied from https://github.com/rootmos/haskeline/blob/master/System/Console/Haskeline/Brick.hs
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE FunctionalDependencies #-}

-- | A single-line Haskeline editor rendered and driven by Brick.
--
-- Haskeline owns the editing buffer and history in a worker thread. Brick
-- forwards keyboard events to that worker and renders snapshots received on
-- the application's 'BC.BChan'. 'contents' is therefore a display snapshot,
-- not a second editable buffer, and may lag behind queued input.
--
-- = Setting up
--
-- Wrap 'ToBrick' in your application's event type and provide a
-- 'HasHaskelineEvent' instance whose prism selects that constructor. Give each
-- editor a distinct resource name.
--
-- Use 'withHaskeline' around the Brick event loop so that its worker is
-- running for the whole application lifetime. It stops the worker on exit
-- and propagates worker failures to the calling thread. For example, with
-- qualified imports @Brick.Haskeline as HB@ and @Brick.BChan as BC@:
--
-- @
-- events <- BC.newBChan 64
-- HB.withHaskeline events SearchEditor \"tag:inbox\" defaultSettings $ \\editor ->
--   runApplication events editor
-- @
--
-- Here @SearchEditor@ is your resource name and @runApplication@ starts your
-- Brick application with @events@ as its application-event channel and
-- @editor@ in its state. Configure completion and history through Haskeline's
-- 'Settings'; this adapter does not read directly from the terminal.
--
-- = Rendering and event handling
--
-- Render the editor with @HB.render hasFocus editor@, passing whether it
-- currently has focus so unfocused editors do not register a cursor.
-- Apply application-specific size limits with Brick's layout combinators.
-- Input remains a single logical line, with horizontal scrolling.
-- Forward keyboard events to 'handleEditorEvent' while the editor is focused.
-- Forward application events to 'handleAppEvent' /even while unfocused/:
-- redraws, layout replies, and submission decisions must continue to be processed.
--
-- For example, assuming @searchEditor@ is a lens into your application state
-- and @applyQuery@ performs your application's search action:
--
-- @
-- onEvent (VtyEvent ev) =
--   zoom searchEditor (HB.handleEditorEvent ev)
-- onEvent ev\@(AppEvent _) = do
--   proposal <- zoom searchEditor (HB.handleAppEvent ev)
--   for_ proposal $ \\submission -> do
--     applyQuery (HB.submittedLine submission)
--     liftIO $ HB.acceptSubmission submission
-- onEvent _ = pure ()
-- @
--
-- Enter proposes a 'Submission'; it does not commit the cancellation
-- baseline. Every proposal returned by 'handleAppEvent' must be accepted
-- with 'acceptSubmission' or declined with 'rejectSubmission', including
-- recoverable application-error paths. Until that decision, further input
-- remains queued. Neither queuing input nor acknowledging a proposal waits
-- for the worker. The first decision wins; repeated acknowledgements do
-- nothing. Acknowledgements govern the baseline, not Haskeline's history.
--
-- 'handleEvent' is a convenience handler that automatically accepts
-- submissions. Use the separate handlers above when Enter must trigger an
-- application action. 'submitLine' queues Enter when an application
-- keybinding intercepts it instead of forwarding it to Haskeline.
--
-- = Replacing and cancelling input
--
-- Use 'setLine' for literal replacement rather than synthesising editing
-- keystrokes. It also installs a cancellation baseline and supersedes pending
-- submissions. 'clearLine' does the same with an empty string.
--
-- 'cancelLine' restores the last accepted or programmatically installed
-- line. It does not revoke a preceding Enter: cancellation queued while a
-- submission is pending runs after that submission's decision.
--
-- These operations are asynchronous. The displayed 'contents' changes only
-- as Brick handles the worker's subsequent events. Internally, buffer
-- generations discard obsolete redraws, while separate submission epochs
-- allow cancellation to preserve Enter and replacement to supersede it.
-- 'handleAppEvent' rejects superseded submissions automatically and always
-- answers layout requests, even stale ones, so neither leaves the worker
-- waiting indefinitely.
module Brick.Haskeline
  ( newWidget
  , withHaskeline
  , HasHaskelineEvent(..)
  , Widget
  , ToBrick(..)
  , ToBrickPayload(..)
  , tbNameL
  , handleEvent
  , handleEditorEvent
  , handleAppEvent
  , Submission
  , submittedLine
  , acceptSubmission
  , rejectSubmission
  , submitLine
  , render
  , layoutLine
  , queueEvent
  , contents
  , cursorPosition
  , nameL
  , clearLine
  , cancelLine
  , setLine
  )
where

import Brick hiding (Widget, render)
import qualified Brick as B
import qualified Brick.BChan as BC
import Data.Foldable (for_)
import Data.Char (isPrint)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Control.Monad.Reader as MTL
import Control.Concurrent
import qualified Control.Concurrent.STM as STM
import Control.Concurrent.Async (withAsync, link)
import Control.Lens (Prism', Lens', lens, view, use, review, preview, modifying)
import Control.Monad (void)
import Control.Exception (Exception, toException)
import qualified Graphics.Vty as V
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.Catch (MonadMask, MonadCatch, MonadThrow, try)
import Control.Monad.Trans.Class (MonadTrans(..))
import System.Console.Haskeline (runInputTBehaviorWithPrefs, defaultPrefs, getInputLineWithInitial, Settings)
import System.Console.Haskeline.Internal (
  Event(..), Key (..), BaseKey(KeyChar), Term(..), TermOps(..), hasShift,
  simpleKey, Layout(..), BaseKey(..), RunTerm(..),
  CommandMonad, EvalTerm(..), setControlBits, ctrlKey,
  metaKey, saveKeys, LineChars, graphemesToString, stringToGraphemes,
  MonadReader(..), Behavior(..))

newtype BufferGeneration = BufferGeneration Integer
  deriving (Eq, Show, Enum)

newtype SubmissionEpoch = SubmissionEpoch Integer
  deriving (Eq, Show, Enum)

data ToBrick n = MkToBrick
  { tbName :: n
    -- ^ Destination widget; application events may share a channel.
  , tbGeneration :: BufferGeneration
    -- ^ Worker's buffer generation when this event was emitted.
  , tbSubmissionEpoch :: SubmissionEpoch
    -- ^ Worker's submission epoch; compared independently of redraw freshness.
  , tbPayload :: ToBrickPayload
    -- ^ Layout request, display update, or submission proposal.
  }

tbNameL :: Lens' (ToBrick n) n
tbNameL = lens tbName (\tb x -> tb { tbName = x })


data ToBrickPayload
  = LayoutRequest (MVar (Maybe Layout))
  | MoveToNextLine
  | PrintLines !String
  | DrawLineDiff LineChars
  | ClearLayout
  | LineSubmitted Submission

-- | An editor proposal awaiting an application decision. The first decision wins.
data Submission = Submission
  { submittedLine :: String
    -- ^ Text proposed by Enter, not yet committed as the cancellation baseline.
  , submissionDecision :: STM.TMVar SubmissionDecision
    -- ^ Initially empty; Brick fills it once and the worker waits for the result.
  }

data SubmissionDecision = Accepted | Rejected

-- | Commit the submitted line as the cancellation baseline and resume input.
acceptSubmission :: Submission -> IO ()
acceptSubmission = decideSubmission Accepted

-- | Keep the previous cancellation baseline and resume input.
rejectSubmission :: Submission -> IO ()
rejectSubmission = decideSubmission Rejected

decideSubmission :: SubmissionDecision -> Submission -> IO ()
decideSubmission accepted submission =
  STM.atomically $ void $ STM.tryPutTMVar (submissionDecision submission) accepted

-- Control events interrupt only the current read, preserving InputT's history.
data LineControl
  = ReplaceLine LineReplacement
  | RestoreLine BufferGeneration
  deriving Show

data LineReplacement = LineReplacement
  { replacementGeneration :: BufferGeneration
    -- ^ Buffer generation to activate when the replacement is processed.
  , replacementEpoch :: SubmissionEpoch
    -- ^ Submission epoch to activate, invalidating proposals from earlier epochs.
  , replacementText :: String
    -- ^ Literal initial text for both the editing buffer and cancellation baseline.
  }
  deriving Show

instance Exception LineControl

class HasHaskelineEvent n e | e -> n where
  _HaskelineEvent :: Prism' e (ToBrick n)

data Runtime n e = Runtime
  { fromBrickChan :: STM.TChan Event
    -- ^ Unbounded input queue for translated keys and editor-control requests.
  , toAppChan :: BC.BChan e
    -- ^ Bounded output queue consumed by Brick, including while unfocused.
  , toAppEventType :: ToBrick n -> e
    -- ^ Wraps worker messages in the application's event type.
  , runtimeName :: n
    -- ^ Widget identity attached to every outgoing worker message.
  , requestedGeneration :: STM.TVar BufferGeneration
    -- ^ Latest generation requested by Brick; advances on replacement or cancel.
  , activeGeneration :: STM.TVar BufferGeneration
    -- ^ Generation reached by the worker; may lag behind queued requests.
  , requestedSubmissionEpoch :: STM.TVar SubmissionEpoch
    -- ^ Latest epoch requested by Brick; advances on replacement, not cancel.
  , activeSubmissionEpoch :: STM.TVar SubmissionEpoch
    -- ^ Epoch reached by the worker and stamped on its submission proposals.
  }

-- | Brick's display snapshot and a private connection to the editor worker.
-- Create a running widget with 'withHaskeline'.
data Widget n e = MkWidget
  { name :: n
    -- ^ Brick resource name used for extent lookup and cursor selection.
  , current :: LineChars
    -- ^ Displayed graphemes before and after the cursor, not the live buffer.
  , runtime :: Runtime n e
    -- ^ Private worker connection and synchronization state, not user settings.
  }

-- | Read-only display snapshot; changes arrive through application events.
contents :: Widget n e -> String
contents w = graphemesToString $ uncurry (++) (current w)

-- | Unscrolled cursor position as a zero-based row and terminal-cell column.
cursorPosition :: Widget n e -> (Int, Int)
cursorPosition w = (0, V.safeWcswidth $ graphemesToString $ fst (current w))

currentL :: Lens' (Widget n e) LineChars
currentL = lens current (\w x -> w { current = x })

nameL :: Lens' (Widget n e) n
nameL = lens name (\w x -> w { name = x })

-- | Allocate an editor without starting its worker. Prefer 'withHaskeline';
-- an independently allocated widget cannot process queued input by itself.
newWidget
  :: (HasHaskelineEvent n e)
  => BC.BChan e
  -> n
  -> String  -- initial text
  -> IO (Widget n e)
newWidget chan n seed = do
  fromBrick <- STM.atomically STM.newTChan
  requested <- STM.newTVarIO (BufferGeneration 0)
  active <- STM.newTVarIO (BufferGeneration 0)
  requestedEpoch <- STM.newTVarIO (SubmissionEpoch 0)
  activeEpoch <- STM.newTVarIO (SubmissionEpoch 0)

  let rt = Runtime
        { fromBrickChan = fromBrick
        , toAppChan = chan
        , toAppEventType = review _HaskelineEvent
        , runtimeName = n
        , requestedGeneration = requested
        , activeGeneration = active
        , requestedSubmissionEpoch = requestedEpoch
        , activeSubmissionEpoch = activeEpoch
        }

  pure MkWidget
    { name = n
    , current = (stringToGraphemes seed, [])
    , runtime = rt
    }

-- | Run an editor worker for the duration of the callback. The initial text
-- is also its initial cancellation baseline; settings control completion
-- and history. The callback must keep consuming the application-event channel.
withHaskeline
  :: (HasHaskelineEvent n e)
  => BC.BChan e
  -> n
  -> String
  -> Settings IO
  -> (Widget n e -> IO a)
  -> IO a
withHaskeline chan n initial settings k = do
  w <- newWidget chan n initial
  withAsync (runWidget w settings) $ \worker -> link worker >> k w

-- | Handle events, automatically accepting submissions. Use 'handleAppEvent'
-- to dispatch an application action before acknowledging a submission.
handleEvent :: (HasHaskelineEvent n e, Eq n) => BrickEvent n e -> EventM n (Widget n e) ()
handleEvent (VtyEvent ev) = handleEditorEvent ev
handleEvent ev@(AppEvent _) =
  handleAppEvent ev >>= mapM_ (liftIO . acceptSubmission)
handleEvent _ = pure ()

-- | Return current submissions for the caller to accept or reject.
-- Superseded submissions are rejected automatically to release the worker.
-- Call this even when the editor is unfocused, and decide every returned
-- proposal so that the worker can resume processing queued input.
handleAppEvent ::
  (HasHaskelineEvent n e, Eq n) =>
  BrickEvent n e ->
  EventM n (Widget n e) (Maybe Submission)
handleAppEvent (AppEvent e) = do
  name <- use nameL
  case preview _HaskelineEvent e of
    Just (MkToBrick n generation epoch p) | n == name -> do
      rt <- gets runtime
      latest <- liftIO $ STM.readTVarIO (requestedGeneration rt)
      case p of
        -- Even stale layout requests must be answered to release the worker.
        LayoutRequest _ -> handlePayload p >> pure Nothing
        -- Cancelling later edits invalidates redraws, not an earlier Enter.
        LineSubmitted submission -> do
          latestEpoch <- liftIO $ STM.readTVarIO (requestedSubmissionEpoch rt)
          if epoch == latestEpoch
            then pure (Just submission)
            else liftIO (rejectSubmission submission) >> pure Nothing
        _ | generation /= latest -> pure Nothing
        _ -> handlePayload p >> pure Nothing
    _ -> pure Nothing
handleAppEvent _ = pure Nothing

handlePayload :: Eq n => ToBrickPayload -> EventM n (Widget n e) ()
handlePayload (LayoutRequest mv) = do
      w <- get
      me <- lookupExtent (name w)
      case me of
        Just (Extent _ _ (wid, he)) -> do
          liftIO . putMVar mv $ Just $ Layout wid he
        Nothing -> do
          liftIO . putMVar mv $ Nothing
handlePayload MoveToNextLine = pure ()
handlePayload (PrintLines _) = pure ()
handlePayload (DrawLineDiff line) = modifying currentL (const line)
handlePayload ClearLayout = modifying currentL (const ([], []))
handlePayload (LineSubmitted _) = pure ()

mkKeyEventMaybe :: V.Key -> [V.Modifier] -> Maybe Event
mkKeyEventMaybe (V.KChar 'u') ms
    | V.MCtrl `elem` ms =
        Just $ KeyInput [ simpleKey (KeyChar (setControlBits 'a'))
                        , simpleKey (KeyChar (setControlBits 'k'))
                        ]
mkKeyEventMaybe (V.KChar c') ms =
    Just $ KeyInput [addModifiers ms $ simpleKey (KeyChar c')]
mkKeyEventMaybe V.KEnter ms =
    Just $ KeyInput [addModifiers ms $ simpleKey (KeyChar '\n')]
mkKeyEventMaybe V.KBS ms =
    Just $ KeyInput [addModifiers ms $ simpleKey Backspace]
mkKeyEventMaybe V.KDel ms =
    Just $ KeyInput [addModifiers ms $ simpleKey Delete]
mkKeyEventMaybe V.KLeft ms =
    Just $ KeyInput [addModifiers ms $ simpleKey LeftKey]
mkKeyEventMaybe V.KRight ms =
    Just $ KeyInput [addModifiers ms $ simpleKey RightKey]
mkKeyEventMaybe V.KUp ms =
    Just $ KeyInput [addModifiers ms $ simpleKey UpKey]
mkKeyEventMaybe V.KDown ms =
    Just $ KeyInput [addModifiers ms $ simpleKey DownKey]
mkKeyEventMaybe V.KHome ms =
    Just $ KeyInput [addModifiers ms $ simpleKey Home]
mkKeyEventMaybe V.KEnd ms =
    Just $ KeyInput [addModifiers ms $ simpleKey End]
mkKeyEventMaybe V.KEsc _ = Just $ KeyInput [simpleKey (KeyChar '\ESC')]
mkKeyEventMaybe _ _ = Nothing

addModifiers :: [V.Modifier] -> Key -> Key
addModifiers [] k' = k'
addModifiers (V.MShift : tl) (Key m bc) =
    addModifiers tl $ Key m {hasShift = True} bc
addModifiers (V.MCtrl : tl) (Key m (KeyChar c')) =
    addModifiers tl $ Key m (KeyChar $ setControlBits c')
addModifiers (V.MCtrl : tl) k' = addModifiers tl . ctrlKey $ k'
addModifiers (V.MMeta : tl) k' = addModifiers tl . metaKey $ k'
addModifiers (V.MAlt : tl) k' = addModifiers tl . metaKey $ k'

handleEditorEvent :: V.Event -> EventM n (Widget n e) ()
handleEditorEvent ev = get >>= liftIO . queueEvent ev

-- | Queue a keyboard event without waiting for the editor worker.
-- Other events are ignored; rendering uses Brick's current available width.
queueEvent :: V.Event -> Widget n e -> IO ()
queueEvent (V.EvKey k ms) w =
  for_ (mkKeyEventMaybe k ms) $
    STM.atomically . STM.writeTChan (fromBrickChan (runtime w))
queueEvent (V.EvPaste b) w =
  case T.decodeUtf8' b of
    Left _ -> pure ()
    Right decoded -> let sanitized = T.unpack . cleanPaste
                         keys = simpleKey . KeyChar <$> sanitized decoded
                     in STM.atomically $ STM.writeTChan (fromBrickChan (runtime w)) $ KeyInput keys
queueEvent _ _ = pure ()

useBrick :: Runtime n e -> Behavior
useBrick c = Behavior (brickRunTerm c)

brickRunTerm :: Runtime n e -> IO RunTerm
brickRunTerm c = do
  let tops =
        TermOps
          { getLayout = getLayout',
            withGetEvent = withGetEvent',
            saveUnusedKeys = saveKeys (fromBrickChan c),
            evalTerm = evalBrickTerm c,
            externalPrint =
              STM.atomically . STM.writeTChan (fromBrickChan c) . ExternalPrint
          }
  return $
    RunTerm
      { putStrOut = putStrOut',
        termOps = Left tops,
        wrapInterrupt = id,
        closeTerm = return ()
      }
  where
    putStrOut' :: String -> IO ()
    putStrOut' s = send c (PrintLines s)

    getLayout' :: IO Layout
    getLayout' = do
      mv <- newEmptyMVar
      send c (LayoutRequest mv)
      ml <- takeMVar mv
      case ml of
        Just l -> return l
        Nothing -> return $ Layout 0 0

    withGetEvent' ::
      forall m a.
      CommandMonad m =>
      (m Event -> m a) ->
      m a
    withGetEvent' f = f $ liftIO $ STM.atomically $ STM.readTChan (fromBrickChan c)

newtype BrickTerm n m a = MkBrickTerm {unBrickTerm :: ReaderT (n, ToBrickPayload -> IO ()) m a}
  deriving
    ( MonadIO,
      MonadMask,
      MonadThrow,
      MonadCatch,
      Monad,
      Applicative,
      Functor,
      MonadReader (n, ToBrickPayload -> IO ())
    )

instance MonadTrans (BrickTerm n) where
  lift = MkBrickTerm . lift

evalBrickTerm :: CommandMonad m => Runtime n e -> EvalTerm m
evalBrickTerm c =
  EvalTerm
    (flip runReaderT (runtimeName c, send c) . unBrickTerm)
    (MkBrickTerm . lift)

instance
  (MonadMask m, MonadIO m, MonadReader Layout m) =>
  Term (BrickTerm n m)
  where
  drawLineDiff _ line = sendToBrick $ DrawLineDiff line
  reposition _ line = sendToBrick $ DrawLineDiff line
  moveToNextLine _ = sendToBrick MoveToNextLine
  printLines ls = sendToBrick $ PrintLines (concat ls)
  clearLayout = sendToBrick ClearLayout
  ringBell _ = return ()

askEnv :: Monad m => BrickTerm n m (n, ToBrickPayload -> IO ())
askEnv = MkBrickTerm MTL.ask

sendToBrick :: MonadIO m => ToBrickPayload -> BrickTerm n m ()
sendToBrick p = do
  (_, f) <- askEnv
  liftIO (f p)


-- | Queue submission. The proposal arrives as a 'LineSubmitted' application
-- event. Further input remains queued until the proposal is accepted or rejected.
submitLine :: Widget n e -> IO ()
submitLine = queueEvent (V.EvKey V.KEnter [])

-- | Render the latest single-line snapshot, scrolling to keep the cursor
-- visible. Register a cursor only when the editor is focused.
-- Widths are terminal cells; clipping never splits a Haskeline grapheme.
render :: Ord n => Bool -> Widget n e -> B.Widget n
render hasFocus w = reportExtent (name w) $ B.Widget Greedy Fixed $ do
  context <- getContext
  let width = view availWidthL context
      (visibleLine, cursorCol) = layoutLine width (current w)
  B.render $ if width <= 0
    then emptyWidget
    else padRight Max $ (if hasFocus
      then showCursor (name w) (Location (cursorCol, 0))
      else id) $
      str visibleLine

-- | Lay out a Haskeline snapshot within a terminal-cell width, returning
-- visible text and its cursor column. Crop only whole graphemes, reserving
-- a cell for the cursor. A non-positive width yields empty text and column zero.
layoutLine :: Int -> LineChars -> (String, Int)
layoutLine width _ | width <= 0 = ("", 0)
layoutLine width (pre, suff) =
  let cursor = V.safeWcswidth (graphemesToString pre)
      graphemeWidth g = V.safeWcswidth (graphemesToString [g])
      -- Drop whole graphemes until the cursor has a cell inside the viewport.
      scrollLeft cells (g:gs)
        | cells >= width = scrollLeft (cells - graphemeWidth g) gs
      scrollLeft cells gs = (cells, gs)
      clipRight cells (g:gs)
        | graphemeWidth g <= cells = g : clipRight (cells - graphemeWidth g) gs
      clipRight _ _ = []
      (cursorCol, visiblePre) = scrollLeft cursor pre
      visibleLine = graphemesToString $ clipRight width (visiblePre ++ suff)
  in (visibleLine, cursorCol)

-- Note: using runInputTBehaviorWithPrefs disables reading the users
-- .haskeline preferences. That's currently a concious decision as
-- otherwise pasted text could cause pain in combination with key
-- mapping in the file.
runWidget :: Widget n e -> Settings IO -> IO ()
runWidget w settings =
  runInputTBehaviorWithPrefs (useBrick (runtime w)) defaultPrefs settings
    (loop (BufferGeneration 0) (SubmissionEpoch 0) (contents w))
  where
    loop generation epoch seed = do
      liftIO $ STM.atomically $ do
        STM.writeTVar (activeGeneration (runtime w)) generation
        STM.writeTVar (activeSubmissionEpoch (runtime w)) epoch
      result <- try (getInputLineWithInitial "" (seed, ""))
      case result of
        Left (ReplaceLine LineReplacement
          { replacementGeneration = next
          , replacementEpoch = nextEpoch
          , replacementText = s
          }) -> loop next nextEpoch s
        Left (RestoreLine next) -> loop next epoch seed
        Right Nothing -> loop generation epoch seed
        Right (Just s) -> do
          decision <- liftIO $ do
            decision <- STM.newEmptyTMVarIO
            send (runtime w) (LineSubmitted (Submission s decision))
            STM.atomically $ STM.readTMVar decision
          case decision of
            Accepted -> loop generation epoch s
            Rejected -> loop generation epoch seed

send :: Runtime n e -> ToBrickPayload -> IO ()
send c payload = do
  (generation, epoch) <- STM.atomically $
    (,) <$> STM.readTVar (activeGeneration c) <*> STM.readTVar (activeSubmissionEpoch c)
  BC.writeBChan (toAppChan c) $
    toAppEventType c (MkToBrick (runtimeName c) generation epoch payload)

-- | Replace the buffer with an empty line.
clearLine :: Widget n e  -> IO ()
clearLine = setLine ""

-- | Restore the last accepted or programmatically installed line.
-- Pending submissions remain valid; cancellation is queued behind their decision.
cancelLine :: Widget n e -> IO ()
cancelLine w = STM.atomically $ controlLine (runtime w) RestoreLine

-- | Queue literal replacement, independent of editing mode and keybindings.
-- Supersedes pending submissions as well as display updates.
setLine :: String -> Widget n e -> IO ()
setLine s w = STM.atomically $ do
  let c = runtime w
  epoch <- succ <$> STM.readTVar (requestedSubmissionEpoch c)
  STM.writeTVar (requestedSubmissionEpoch c) epoch
  controlLine c $ \generation -> ReplaceLine LineReplacement
    { replacementGeneration = generation
    , replacementEpoch = epoch
    , replacementText = s
    }

controlLine :: Runtime n e -> (BufferGeneration -> LineControl) -> STM.STM ()
controlLine c command = do
  generation <- succ <$> STM.readTVar (requestedGeneration c)
  STM.writeTVar (requestedGeneration c) generation
  STM.writeTChan (fromBrickChan c) (ErrorEvent (toException (command generation)))

-- | Sanitise the pasted text coming from the clip board
-- Normalize line breaks and tabs to spaces, then retain only printable
-- characters. This removes Unicode joiners to prevent Haskeline from
-- discarding the rest of a key batch. Preserving joiners would require
-- literal insertion rather than key events.
cleanPaste :: T.Text -> T.Text
cleanPaste =
    T.filter isPrint
    . T.map (\c -> if c `elem` ['\r', '\n', '\t'] then ' ' else c)
    . T.replace (T.pack "\r\n") (T.pack "\n")
