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

  redoLayout (WindowCard config@WindowCardConfig {barSize, barColor, cardCornerRadius} windowmap shapes _) _ stack window_rects = do
    let decorated = filter (shouldDecorate config . snd) window_rects
    let windows_to_remove = [(w, w') | (w, w') <- M.toList windowmap, w `notElem` map fst decorated]
    let windows_to_add = [(w, r) | (w, r) <- decorated, w `M.notMember` windowmap]

    -- remove and delete decoration windows that ought to be removed:
    let windowmap' = foldl (flip M.delete) windowmap $ map fst windows_to_remove
    disposeCards shapes windows_to_remove
    -- create and add decoration windows that ought to be created:
    new_windows <- forM windows_to_add $ \(_, rect@(Rectangle _ _ width height)) -> do
      let rect' = rect {rect_width = fi barSize}
      let mask = exposureMask .|. buttonPressMask .|. pointerMotionMask .|. leaveWindowMask
      w <- createNewWindow rect' (Just mask) barColor True
      d <- asks display
      io $ setClassHint d w $ ClassHint "xmonad-decoration" "xmonad"

      return $ DecorationWindow w
    let windowmap'' = foldl (\acc (w, w') -> M.insert w w' acc) windowmap' $ zip (fst <$> windows_to_add) new_windows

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
            handleEvent config windowmap current_window e
            return Nothing
    | Just Hide <- fromMessage message = dispose
    | Just ReleaseResources <- fromMessage message = dispose
    | otherwise = return Nothing
    where
      dispose = do
        disposeCards shapes (M.toList windowmap)
        return $ Just $ WindowCard config M.empty emptyShapeState Nothing

disposeCards :: ShapeState -> [(Window, DecorationWindow)] -> X ()
disposeCards shapes cards = do
  clearCardShapes shapes (map fst cards)
  deleteWindows $ map (xwin . snd) cards

handleEvent :: (ButtonAction a) => WindowCardConfig a -> Bimap Window DecorationWindow -> Maybe Window -> Event -> X ()
handleEvent c@WindowCardConfig {barButtons, dragStartAction, dragEndAction} windowmap current_window event
  | PropertyEvent {ev_window = w} <- event,
    Just w' <- M.lookup w windowmap =
      redrawWindow c (Just w == current_window) Nothing w'
  | ExposeEvent {ev_window = w} <- event,
    Just w' <- M.lookupR (DecorationWindow w) windowmap =
      redrawWindow c (Just w' == current_window) Nothing (DecorationWindow w)
  | ButtonEvent {ev_window = w', ev_event_type = et, ev_x = ex, ev_y = ey} <- event,
    et == buttonPress,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      considerClick 0 barButtons ex ey w
  | MotionEvent {ev_window = w', ev_event_type = et, ev_x, ev_y} <- event,
    et == motionNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      redrawWindow c (Just w == current_window) (Just (ev_x, ev_y)) (DecorationWindow w')
  | CrossingEvent {ev_window = w', ev_event_type = et} <- event,
    et == leaveNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      redrawWindow c (Just w == current_window) Nothing (DecorationWindow w')
  | otherwise = return ()
  where
    considerClick :: (ButtonAction a) => Int -> [BarButton a] -> CInt -> CInt -> Window -> X ()
    considerClick i ((BarButton _ _ _ action) : buttons) x y w
      | buttonHit c i (x, y) = runAction action w
      | otherwise = considerClick (succ i) buttons x y w
    considerClick _ [] x y w = do
      -- pressed on the bar, not on a button
      d <- asks display
      (_, _, _, win_w, win_h, _, _) <- io $ getGeometry d w

      runAction dragStartAction w
      start_time <- io getCurrentTime
      mouseDrag (\x' y' -> sendMessage $ DraggingWindow w $ Rectangle (x' - fi x) (y' - fi y) win_w win_h) do
        end_time <- io getCurrentTime
        sendMessage DraggingStopped
        when (end_time `diffUTCTime` start_time <= (300 / 10 ^ 3 :: NominalDiffTime)) $
          focus w
        runAction dragEndAction w

redrawWindow :: WindowCardConfig a -> Bool -> Maybe (CInt, CInt) -> DecorationWindow -> X ()
redrawWindow c@WindowCardConfig {buttonSize, buttonSizeIncrease, barButtons, barColor, iconColor, inactiveButtonColor} is_current pointer (DecorationWindow w) = do
  d <- asks display
  gc <- io $ createGC d w
  io $ setGraphicsExposures d gc False

  colorBar <- stringToPixel d barColor
  colorIcon <- stringToPixel d iconColor
  colorGray <- stringToPixel d inactiveButtonColor

  forM_ (zip [0 ..] barButtons) \(i, BarButton color hoverColor icon onPress) -> do
    color' <- stringToPixel d color
    hoverColor' <- stringToPixel d hoverColor

    let (left, top) = buttonPosition c i
        x = fi left
        y = fi top
        is_focused = maybe False (buttonHit c i) pointer

    io $ setForeground d gc colorBar
    io $ fillRectangle d w gc (x - fi buttonSizeIncrease) (y - fi buttonSizeIncrease) (fi buttonSize + 2 * fi buttonSizeIncrease) (fi buttonSize + 2 * fi buttonSizeIncrease)

    io $ setForeground d gc $ if is_focused then hoverColor' else if is_current then color' else colorGray

    -- fillRectangle d w gc x y buttonSize buttonSize
    if is_focused
      then io $ fillArc d w gc (x - fi buttonSizeIncrease) (y - fi buttonSizeIncrease) (fi buttonSize + 2 * fi buttonSizeIncrease) (fi buttonSize + 2 * fi buttonSizeIncrease) 0 (360 * 64)
      else io $ fillArc d w gc x y (fi buttonSize) (fi buttonSize) 0 (360 * 64)

    io $ setForeground d gc colorIcon

    when is_focused do
      let (width, height) = iconDims icon
      let x' = x + fi (buttonSize - width) `div` 2 + 1
          y' = y + fi (buttonSize - height) `div` 2 + 1
      io $ drawPoints d w gc (iconToPoints x' y' icon) coordModeOrigin

  io $ freeGC d gc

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

iconDims :: [[Bool]] -> (Int, Int)
iconDims img@(h : _) = (length h, length img)
iconDims [] = (0, 0)

iconToPoints :: Position -> Position -> [[Bool]] -> [Point]
iconToPoints x y icon = [Point (x + j) (y + i) | (i, row) <- zip [0 ..] icon, (j, bit) <- zip [0 ..] row, bit]
