{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ViewPatterns #-}

module XMonad.Csillag.Layouts.WindowCard
  ( windowCard,
    WindowCard,
    WindowCardConfig (..),
    ButtonAction (..),
    BarButton (..),
    defaultWindowCardConfig,
    DecorationWindow (..),
    syncRails,
    disposeCards,
    handleRailEvent,
    mouseDragFromRoot,
    redrawWindow,
  )
where

import Control.Monad
import Data.Bimap (Bimap)
import Data.Bimap qualified as M
import Data.List (stripPrefix, (\\))
import Data.Time (NominalDiffTime, diffUTCTime, getCurrentTime)
import Foreign.C.Types (CInt)
import XMonad
import XMonad.Actions.AfterDrag
import XMonad.Csillag.Layouts.WindowCardCircle (drawCircle)
import XMonad.Csillag.Layouts.WindowCardShape
import XMonad.Layout.DraggingVisualizer
import XMonad.Layout.LayoutModifier
import XMonad.StackSet qualified as W
import XMonad.Util.XUtils

instance (Read a, Read b, Ord a, Ord b) => Read (Bimap a b) where
  readsPrec p = readParen (p > 10) $ \r -> do
    ("fromList", s) <- lex r
    (xs, t) <- reads s
    return (M.fromList xs, t)

newtype DecorationWindow = DecorationWindow {xwin :: Window} deriving (Show, Read, Eq, Ord)

class (Show a, Read a) => ButtonAction a where
  runAction :: a -> Window -> X ()

data WindowCardConfig a = WindowCardConfig
  { barSize :: Int,
    cardCornerRadius :: Int,
    buttonSize :: Int,
    buttonSizeIncrease :: Int,
    buttonSpacing :: Int,
    barButtons :: [BarButton a],
    barColor :: String,
    iconColor :: String,
    inactiveButtonColor :: String,
    dragStartAction :: a,
    dragEndAction :: a
  }
  deriving (Show, Read)

data BarButton a = BarButton
  { button_color :: String,
    button_hoverColor :: String,
    button_icon :: [[Bool]],
    button_onPress :: a
  }
  deriving (Show, Read)

data DefaultButtonAction = KillWindow | Noop deriving (Show, Read)

instance ButtonAction DefaultButtonAction where
  runAction KillWindow = killWindow
  runAction Noop = const $ return ()

defaultWindowCardConfig :: WindowCardConfig DefaultButtonAction
defaultWindowCardConfig =
  WindowCardConfig
    { barSize = 24,
      cardCornerRadius = 0,
      buttonSize = 10,
      buttonSizeIncrease = 1,
      buttonSpacing = 10,
      barButtons =
        [ BarButton
            { button_color = "#cc0000",
              button_hoverColor = "#ff0000",
              button_icon =
                map
                  (map (== 1))
                  [ [1, 0, 0, 0, 0, 0, 1],
                    [0, 1, 0, 0, 0, 1, 0],
                    [0, 0, 1, 0, 1, 0, 0],
                    [0, 0, 0, 1, 0, 0, 0],
                    [0, 0, 1, 0, 1, 0, 0],
                    [0, 1, 0, 0, 0, 1, 0],
                    [1, 0, 0, 0, 0, 0, 1]
                  ],
              button_onPress = KillWindow
            }
        ],
      barColor = "#000000",
      iconColor = "#222222",
      inactiveButtonColor = "#333333",
      dragStartAction = Noop,
      dragEndAction = Noop
    }

data WindowCard a w = WindowCard
  { windowcard_config :: WindowCardConfig a,
    windowcard_windowmap :: (Bimap Window DecorationWindow),
    windowcard_shapes :: ShapeState,
    windowcard_currentwindow :: Maybe Window
  }
  deriving (Read, Show)

windowCard config = ModifiedLayout $ WindowCard config M.empty emptyShapeState Nothing

instance (ButtonAction a) => LayoutModifier (WindowCard a) Window where
  modifierDescription (WindowCard _ _ _ _) = "WindowCard"

  redoLayout (WindowCard config@WindowCardConfig {barSize, cardCornerRadius} windowmap shapes _) _ stack window_rects = do
    let decorated = filter (shouldDecorate config . snd) window_rects
    windowmap'' <- syncRails config shapes windowmap [(w, r {rect_width = fi barSize}) | (w, r) <- decorated]

    let targets =
          [ (w, CardShape (xwin w') (rect_width r - fi barSize, rect_height r))
            | (w, r) <- decorated,
              Just w' <- [M.lookup w windowmap'']
          ]
    shapes' <- syncCardShapes cardCornerRadius (fi barSize) targets shapes

    -- finally, assemble everything together for the return
    let window_rects' = window_rects >>= \(w, r) -> case M.lookup w windowmap'' of
          Just w' -> [(w, shrinkWindowRectangle config r), (xwin w', r {rect_width = fi barSize})]
          Nothing -> [(w, r)]
    let layout' = WindowCard config windowmap'' shapes' $ fmap W.focus stack
    return (window_rects', Just layout')

  handleMess layout@(WindowCard config@WindowCardConfig {barSize, cardCornerRadius} windowmap shapes current_window) message
    | Just e <- fromMessage message = do
        checked <- handleShapeTimer cardCornerRadius (fi barSize) shapes e
        case checked of
          Just shapes' -> return $ Just layout {windowcard_shapes = shapes'}
          Nothing -> do
            handleRailEvent config (const (repeat True)) (dragTiledCard config) windowmap current_window e
            return Nothing
    | Just Hide <- fromMessage message = dispose
    | Just ReleaseResources <- fromMessage message = dispose
    | otherwise = return Nothing
    where
      dispose = do
        disposeCards shapes (M.toList windowmap)
        return $ Just $ WindowCard config M.empty emptyShapeState Nothing

-- Keep one rail per client in the requested set. The caller places/maps the rails.
syncRails :: WindowCardConfig a -> ShapeState -> Bimap Window DecorationWindow -> [(Window, Rectangle)] -> X (Bimap Window DecorationWindow)
syncRails WindowCardConfig {barColor} shapes rails desired = do
  let removed = filter ((`notElem` map fst desired) . fst) (M.toList rails)
      added = filter ((`M.notMember` rails) . fst) desired
  disposeCards shapes removed
  foldM addRail (foldl (flip M.delete) rails (map fst removed)) added
  where
    addRail acc (client, rect) = do
      let mask = exposureMask .|. buttonPressMask .|. pointerMotionMask .|. leaveWindowMask
      w <- createNewWindow rect (Just mask) barColor True
      withDisplay $ \d -> io $ setClassHint d w $ ClassHint "xmonad-decoration" "xmonad"
      return $ M.insert client (DecorationWindow w) acc

disposeCards :: ShapeState -> [(Window, DecorationWindow)] -> X ()
disposeCards shapes cards = do
  clearCardShapes shapes (map fst cards)
  deleteWindows $ map (xwin . snd) cards

handleRailEvent :: (ButtonAction a) => WindowCardConfig a -> (Window -> [Bool]) -> (Window -> CInt -> CInt -> X ()) -> Bimap Window DecorationWindow -> Maybe Window -> Event -> X ()
handleRailEvent c buttonsFor dragCard windowmap current_window event
  | PropertyEvent {ev_window = w} <- event,
    Just w' <- M.lookup w windowmap = redraw w Nothing w'
  | ExposeEvent {ev_window = w, ev_count = 0} <- event,
    Just w' <- M.lookupR (DecorationWindow w) windowmap = redraw w' Nothing (DecorationWindow w)
  | ButtonEvent {ev_window = w', ev_event_type = et, ev_x = ex, ev_y = ey} <- event,
    et == buttonPress,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      considerClick (enabledButtons c (buttonsFor w)) ex ey w
  | MotionEvent {ev_window = w', ev_event_type = et, ev_x, ev_y} <- event,
    et == motionNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap = redraw w (Just (ev_x, ev_y)) (DecorationWindow w')
  | CrossingEvent {ev_window = w', ev_event_type = et} <- event,
    et == leaveNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap = redraw w Nothing (DecorationWindow w')
  | otherwise = return ()
  where
    redraw w = redrawWindow c (buttonsFor w) (Just w == current_window)
    considerClick ((i, BarButton _ _ _ action) : buttons) x y w
      | buttonHit c i (x, y) = runAction action w
      | otherwise = considerClick buttons x y w
    considerClick [] x y w = dragCard w x y

-- Number the slots before hiding buttons so the other controls don't move.
enabledButtons :: WindowCardConfig a -> [Bool] -> [(Int, BarButton a)]
enabledButtons c enabled = [slot | (slot, True) <- zip (zip [0 ..] (barButtons c)) enabled]

dragTiledCard :: ButtonAction a => WindowCardConfig a -> Window -> CInt -> CInt -> X ()
dragTiledCard WindowCardConfig {dragStartAction, dragEndAction} w x y = do
  d <- asks display
  (_, _, _, win_w, win_h, _, _) <- io $ getGeometry d w
  runAction dragStartAction w
  start_time <- io getCurrentTime
  mouseDragFromRoot (\x' y' -> sendMessage $ DraggingWindow w $ Rectangle (x' - fi x) (y' - fi y) win_w win_h) do
    end_time <- io getCurrentTime
    sendMessage DraggingStopped
    when (end_time `diffUTCTime` start_time <= (300 / 10 ^ 3 :: NominalDiffTime)) $
      focus w
    runAction dragEndAction w

-- The pointer grab targets the root. A motion event queued before the grab
-- can still target the rail, whose local coordinates are not screen positions.
mouseDragFromRoot :: (Position -> Position -> X ()) -> X () -> X ()
mouseDragFromRoot onMotion onRelease = do
  root <- asks theRoot
  mouseDrag (\x y -> do
    event <- asks currentEvent
    case event of
      Just MotionEvent {ev_window = w} | w == root -> onMotion x y
      _ -> pure ()) onRelease

redrawWindow :: WindowCardConfig a -> [Bool] -> Bool -> Maybe (CInt, CInt) -> DecorationWindow -> X ()
redrawWindow c@WindowCardConfig {barSize, barButtons, buttonSize, buttonSizeIncrease, barColor, iconColor, inactiveButtonColor} enabled is_current pointer (DecorationWindow w) =
  when (barSize > 0 && buttonSize > 0 && not (null barButtons) && height > 0) $ withDisplay $ \d -> do
    let width = fi barSize
    canvas <- io $ createPixmap d w width (fi height) (defaultDepth d (defaultScreen d))
    gc <- io $ createGC d canvas
    colorBar <- stringToPixel d barColor
    io $ do
      setGraphicsExposures d gc False
      setForeground d gc colorBar
      fillRectangle d canvas gc 0 0 width (fi height)
    forM_ (enabledButtons c enabled) \(i, BarButton color hoverColor icon _) -> do
      let (left, top) = buttonPosition c i
          x = fi left
          y = fi top
      if maybe False (buttonHit c i) pointer
        then drawCircle canvas gc (x - fi buttonSizeIncrease) (y - fi buttonSizeIncrease) (fi buttonSize + 2 * fi buttonSizeIncrease) barColor hoverColor (Just (iconColor, icon))
        else drawCircle canvas gc x y (fi buttonSize) barColor (if is_current then color else inactiveButtonColor) Nothing
    io $ do
      copyArea d canvas w gc 0 0 width (fi height) 0 0
      freeGC d gc
      freePixmap d canvas
  where
    height = snd (buttonPosition c (length barButtons - 1)) + buttonSize + buttonSizeIncrease

buttonPosition :: WindowCardConfig a -> Int -> (Int, Int)
buttonPosition WindowCardConfig {barSize, buttonSize, buttonSpacing} i =
  ((barSize - buttonSize) `div` 2, buttonSpacing * (i + 1) + buttonSize * i + 1)

buttonHit :: WindowCardConfig a -> Int -> (CInt, CInt) -> Bool
buttonHit c@WindowCardConfig {buttonSize, buttonSpacing} i (x, y) =
  buttonSize > 0 && dx * dx + dy * dy <= diameter * diameter
  where
    (left, top) = buttonPosition c i
    -- Four pixels of tolerance, limited so neighboring targets don't overlap.
    padding = min 4 (max 0 buttonSpacing `div` 2)
    diameter = buttonSize + 2 * padding
    dx = 2 * (fi x - left) + 1 - buttonSize
    dy = 2 * (fi y - top) + 1 - buttonSize

shouldDecorate :: WindowCardConfig a -> Rectangle -> Bool
shouldDecorate WindowCardConfig {barSize} (Rectangle _ _ w h) = barSize > 0 && w > fi barSize && h > 0

shrinkWindowRectangle :: WindowCardConfig a -> Rectangle -> Rectangle
shrinkWindowRectangle WindowCardConfig {barSize} (Rectangle x y w h) =
  Rectangle (x + fi barSize) y (w - fi barSize) h
