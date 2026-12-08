-- copied from https://github.com/rootmos/haskeline/blob/master/System/Console/Haskeline/Brick.hs
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE FunctionalDependencies #-}

module Brick.Haskeline
  ( newWidget
  , withHaskeline
  , HasHaskelineEvent(..)
  , Widget
  , Config
  , ToBrick(..)
  , ToBrickPayload(..)
  , tbNameL
  , handleEvent
  , handleEditorEvent
  , handleAppEvent
  , submitLine
  , render
  , fromBrickChan
  , useBrick
  , contents
  , cursorPosition
  , configL
  , nameL
  , clearLine
  , cancelLine
  , setLine
  )
where

import Brick hiding (Widget, render)
import qualified Brick as B
import qualified Brick.BChan as BC
import GHC.Conc (atomically)
import Data.Foldable (for_)
import qualified Control.Monad.Reader as MTL
import Control.Concurrent
import Control.Concurrent.STM (TVar, TChan, readTChan, newTChan, writeTChan, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Concurrent.Async (withAsync, link)
import Control.Lens (Prism', Lens', lens, view, use, review, preview, modifying)
import Control.Monad (void)
import Control.Exception (Exception, toException)
import qualified Graphics.Vty as V
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.Catch (MonadMask, MonadCatch, MonadThrow, try)
import Control.Monad.Trans.Class (MonadTrans(..))
import System.Console.Haskeline (runInputTBehavior, getInputLineWithInitial, Settings)
import System.Console.Haskeline.Internal (
  Event(..), Key (..), BaseKey(KeyChar), Term(..), TermOps(..), hasShift,
  simpleKey, Layout(..), BaseKey(..), RunTerm(..),
  CommandMonad, EvalTerm(..), setControlBits, ctrlKey,
  metaKey, saveKeys, graphemesToString, MonadReader(..), Behavior(..))

data ToBrick n = MkToBrick
  { tbName :: n
  , tbGeneration :: Integer
  , tbPayload :: ToBrickPayload
  }

tbNameL :: Lens' (ToBrick n) n
tbNameL = lens tbName (\tb x -> tb { tbName = x })


data ToBrickPayload
  = LayoutRequest (MVar (Maybe Layout))
  | MoveToNextLine
  | PrintLines !String
  | DrawLineDiff (String, String)
  | ClearLayout
  | LineSubmitted String

-- Control events interrupt only the current read, preserving InputT's history.
data LineControl
  = ReplaceLine Integer String
  | RestoreLine Integer
  deriving Show

instance Exception LineControl

class HasHaskelineEvent n e | e -> n where
  _HaskelineEvent :: Prism' e (ToBrick n)

data Config n e = MkConfig
  { fromBrickChan :: TChan Event
  , toAppChan :: BC.BChan e
  , toAppEventType :: ToBrick n -> e
  , fromAppEventType :: e -> Maybe (ToBrick n)
  , configName :: n
  , requestedGeneration :: TVar Integer
  , activeGeneration :: TVar Integer
  }

fromBrickChanL :: Lens' (Config n e) (TChan Event)
fromBrickChanL = lens fromBrickChan (\as x -> as { fromBrickChan = x })

data Widget n e = MkWidget
  { name :: n
  , current :: (String, String)
  , extent :: Maybe (Int, Int)
  , config :: Config n e
  }

-- | Read-only display snapshot; changes arrive through application events.
contents :: Widget n e -> String
contents w = uncurry (++) (current w)

cursorPosition :: Widget n e -> (Int, Int)
cursorPosition w = (0, length (fst (current w)))

currentL :: Lens' (Widget n e) (String, String)
currentL = lens current (\w x -> w { current = x })

extentL :: Lens' (Widget n e) (Maybe (Int, Int))
extentL = lens extent (\w x -> w { extent = x })

configL :: Lens' (Widget n e) (Config n e)
configL = lens config (\w x -> w { config = x })

nameL :: Lens' (Widget n e) n
nameL = lens name (\w x -> w { name = x })

newWidget
  :: (HasHaskelineEvent n e)
  => BC.BChan e
  -> n
  -> String  -- initial text
  -> IO (Widget n e)
newWidget chan n seed = do
  fromBrick <- atomically newTChan
  requested <- newTVarIO 0
  active <- newTVarIO 0

  let cfg = MkConfig
        { fromBrickChan = fromBrick
        , toAppChan = chan
        , toAppEventType = review _HaskelineEvent
        , fromAppEventType = preview _HaskelineEvent
        , configName = n
        , requestedGeneration = requested
        , activeGeneration = active
        }

  pure MkWidget
    { name = n
    , current = (seed, "")
    , extent = Nothing
    , config = cfg
    }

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

handleEvent :: (HasHaskelineEvent n e, Eq n) => BrickEvent n e -> EventM n (Widget n e) ()
handleEvent (VtyEvent ev) = handleEditorEvent ev
handleEvent ev@(AppEvent _) = void (handleAppEvent ev)
handleEvent _ = pure ()

handleAppEvent ::
  (HasHaskelineEvent n e, Eq n) =>
  BrickEvent n e ->
  EventM n (Widget n e) (Maybe String)
handleAppEvent (AppEvent e) = do
  name <- use nameL
  case preview _HaskelineEvent e of
    Just (MkToBrick n generation p) | n == name -> do
      cfg <- use configL
      latest <- liftIO $ readTVarIO (requestedGeneration cfg)
      case p of
        -- Even stale layout requests must be answered to release the worker.
        LayoutRequest _ -> handlePayload p >> pure Nothing
        _ | generation /= latest -> pure Nothing
        LineSubmitted s -> pure (Just s)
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
          put $ w {extent = Just (wid, he)}
        Nothing -> do
          liftIO . putMVar mv $ Nothing
          put w
handlePayload MoveToNextLine = pure ()
handlePayload (PrintLines _) = pure ()
handlePayload (DrawLineDiff line) = modifying currentL (const line)
handlePayload ClearLayout = modifying currentL (const ("", ""))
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

handleEditorEvent :: Eq n => V.Event -> EventM n (Widget n e) ()
handleEditorEvent (V.EvResize _ _) = do
  n <- use nameL
  me <- lookupExtent n
  case me of
    Just (Extent _ _ dims) -> modifying extentL (const (Just dims))
    Nothing -> return ()
handleEditorEvent (V.EvKey k ms) = do
  ch <- use (configL . fromBrickChanL)
  for_ (mkKeyEventMaybe k ms) (liftIO . atomically . writeTChan ch)
handleEditorEvent _ = pure ()

useBrick :: Config n e -> Behavior
useBrick c = Behavior (brickRunTerm c)

brickRunTerm :: Config n e -> IO RunTerm
brickRunTerm c = do
  let tops =
        TermOps
          { getLayout = getLayout',
            withGetEvent = withGetEvent',
            saveUnusedKeys = saveKeys (fromBrickChan c),
            evalTerm = evalBrickTerm c,
            externalPrint =
              atomically . writeTChan (fromBrickChan c) . ExternalPrint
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
    withGetEvent' f = f $ liftIO $ atomically $ readTChan (fromBrickChan c)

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

evalBrickTerm :: CommandMonad m => Config n e -> EvalTerm m
evalBrickTerm c =
  EvalTerm
    (flip runReaderT (configName c, send c) . unBrickTerm)
    (MkBrickTerm . lift)

instance
  (MonadMask m, MonadIO m, MonadReader Layout m) =>
  Term (BrickTerm n m)
  where
  drawLineDiff _ (pre, suff) = sendToBrick $ DrawLineDiff (graphemesToString pre, graphemesToString suff)
  reposition _ (pre, suff) = sendToBrick $ DrawLineDiff (graphemesToString pre, graphemesToString suff)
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


-- | Queue submission. The result arrives as a 'LineSubmitted' application event.
submitLine :: Widget n e -> IO ()
submitLine = atomically . flip writeTChan ev . view (configL . fromBrickChanL)
  where ev = KeyInput [simpleKey (KeyChar '\n')]

render :: Ord n => Widget n e -> B.Widget n
render
  ( MkWidget
      { name = n,
        current = (pre, suff),
        extent = mext
      }
    ) =
  let line = pre ++ suff
      cursor = length pre
      -- Add scrolling behaviour if Term is too small
      width = fmap fst mext
      offset = case width of
        Just w | cursor >= w -> max 0 (cursor - w + 1)
        Just _ -> 0
        Nothing -> 0
      visibleLine = drop offset line
      cursorCol = cursor - offset
  in
    reportExtent n
    $ vLimit 1
    $ padRight Max
    $ showCursor n (Location (cursorCol, 0))
    $ str visibleLine

runWidget :: Widget n e -> Settings IO -> IO ()
runWidget w settings =
  runInputTBehavior (useBrick (config w)) settings (loop 0 (contents w))
  where
    loop generation seed = do
      liftIO $ atomically $ writeTVar (activeGeneration (config w)) generation
      result <- try (getInputLineWithInitial "" (seed, ""))
      case result of
        Left (ReplaceLine next s) -> loop next s
        Left (RestoreLine next) -> loop next seed
        Right Nothing -> loop generation seed
        Right (Just s) -> do
          liftIO $ send (config w) (LineSubmitted s)
          loop generation s

send :: Config n e -> ToBrickPayload -> IO ()
send c payload = do
  generation <- readTVarIO (activeGeneration c)
  BC.writeBChan (toAppChan c) $
    toAppEventType c (MkToBrick (configName c) generation payload)

-- | Replace the buffer with an empty line.
clearLine :: Widget n e  -> IO ()
clearLine = setLine ""

-- | Restore the last submitted or programmatically installed line.
cancelLine :: Widget n e -> IO ()
cancelLine = controlLine RestoreLine

-- | Queue literal replacement, independent of editing mode and keybindings.
setLine :: String -> Widget n e -> IO ()
setLine s = controlLine (`ReplaceLine` s)

controlLine :: (Integer -> LineControl) -> Widget n e -> IO ()
controlLine command w = atomically $ do
  let c = config w
  generation <- (+ 1) <$> readTVar (requestedGeneration c)
  writeTVar (requestedGeneration c) generation
  writeTChan (fromBrickChan c) (ErrorEvent (toException (command generation)))
