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
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, diffUTCTime, getCurrentTime)
import Foreign.C.Types (CInt)
import XMonad
import XMonad.Actions.AfterDrag
import XMonad.Csillag.Layouts.WindowCardShape
import XMonad.Layout.DraggingVisualizer
import XMonad.Layout.LayoutModifier
import XMonad.StackSet qualified as W
import XMonad.Util.Timer (TimerId, handleTimer, startTimer)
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
    windowcard_shapes :: Map.Map Window (Dimension, Dimension),
    windowcard_shape_check :: Maybe (TimerId, Set.Set Window),
    windowcard_currentwindow :: Maybe Window
  }
  deriving (Read, Show)

windowCard config = ModifiedLayout $ WindowCard config M.empty Map.empty Nothing Nothing

instance (ButtonAction a) => LayoutModifier (WindowCard a) Window where
  modifierDescription _ = "WindowCard"

  redoLayout (WindowCard config@WindowCardConfig {barSize, barColor, cardCornerRadius} windowmap shapes pending _) _ stack window_rects = do
    let decorated = filter (shouldDecorate config . snd) window_rects
        removed = [(w, rail) | (w, rail) <- M.toList windowmap, w `notElem` map fst decorated]
        added = [(w, r) | (w, r) <- decorated, w `M.notMember` windowmap]
        retained = foldl (flip M.delete) windowmap (map fst removed)
    disposeCards shapes removed

    d <- asks display
    newRails <- forM added $ \(w, rect) -> do
      let mask = exposureMask .|. buttonPressMask .|. pointerMotionMask .|. leaveWindowMask
      rail <- createNewWindow (rect {rect_width = fi barSize}) (Just mask) barColor True
      io $ setClassHint d rail $ ClassHint "xmonad-decoration" "xmonad"
      return (w, DecorationWindow rail)
    let active = foldl (\m (w, rail) -> M.insert w rail m) retained newRails

    border <- asks (borderWidth . XMonad.config)
    shapes' <- if cardCornerRadius <= 0 || border /= 0
      then return Map.empty
      else do
        marker <- getAtom "_XMONAD_WINDOWCARD"
        updates <- forM decorated $ \(w, rect) -> do
          let rail = xwin (active M.! w)
              size@(width, height) = (rect_width rect - fi barSize, rect_height rect)
              previous = Map.lookup w shapes
          applied <- if previous == Just size
            then return True
            else io $ markCardShape d marker cardCornerRadius rail w (fi barSize) width height
          unless applied $ when (previous /= Nothing) $ io $ clearCardShape d marker rail w
          return $ if applied then Just (w, size) else Nothing
        return $ Map.fromList (catMaybes updates)

    let changed = Map.keysSet $ Map.filterWithKey (\w size -> Map.lookup w shapes /= Just size) shapes'
        queued = changed `Set.union` (Map.keysSet shapes' `Set.intersection` maybe Set.empty snd pending)
    -- XMonad configures the client after redoLayout returns. Give the client
    -- time to process the resize; batch checks instead of polling for shapes.
    pending' <- if Set.null queued
      then return Nothing
      else do
        timer <- maybe (startTimer (1 / 10)) (return . fst) pending
        return $ Just (timer, queued)

    let place (w, r) = case M.lookup w active of
          Just rail -> [(w, shrinkWindowRectangle config r), (xwin rail, r {rect_width = fi barSize})]
          Nothing -> [(w, r)]
    return (concatMap place window_rects, Just $ WindowCard config active shapes' pending' (fmap W.focus stack))

  handleMess layout@(WindowCard config windowmap shapes pending current_window) message
    | Just e <- fromMessage message = do
        checked <- case pending of
          Just (timer, queued) -> handleTimer timer e $ do
            checkCardShapes config windowmap shapes queued
            return $ Just layout {windowcard_shape_check = Nothing}
          Nothing -> return Nothing
        case checked of
          Just _ -> return checked
          Nothing -> handleEvent config windowmap current_window e >> return Nothing
    | Just Hide <- fromMessage message = dispose
    | Just ReleaseResources <- fromMessage message = dispose
    | otherwise = return Nothing
    where
      dispose = do
        disposeCards shapes (M.toList windowmap)
        return $ Just $ WindowCard config M.empty Map.empty Nothing Nothing

checkCardShapes :: WindowCardConfig a -> Bimap Window DecorationWindow -> Map.Map Window (Dimension, Dimension) -> Set.Set Window -> X ()
checkCardShapes WindowCardConfig {barSize, cardCornerRadius} windowmap shapes queued = withDisplay $ \d -> do
  marker <- getAtom "_XMONAD_WINDOWCARD"
  forM_ (Set.toList queued) $ \w ->
    case (M.lookup w windowmap, Map.lookup w shapes) of
      (Just rail, Just (width, height)) -> withWindowAttributes d w $ \wa ->
        when (wa_map_state wa == waIsViewable && wa_width wa == fi width && wa_height wa == fi height && wa_border_width wa == 0) $
          io $ restoreMissingClientShape d marker cardCornerRadius (xwin rail) w (fi barSize) width height
      _ -> return ()

disposeCards :: Map.Map Window (Dimension, Dimension) -> [(Window, DecorationWindow)] -> X ()
disposeCards shapes cards = do
  let shaped = filter ((`Map.member` shapes) . fst) cards
  unless (null shaped) $ withDisplay $ \d -> do
    marker <- getAtom "_XMONAD_WINDOWCARD"
    forM_ shaped $ \(w, rail) -> io $ clearCardShape d marker (xwin rail) w
  deleteWindows $ map (xwin . snd) cards

handleEvent :: (ButtonAction a) => WindowCardConfig a -> Bimap Window DecorationWindow -> Maybe Window -> Event -> X ()
handleEvent c@WindowCardConfig {buttonSize, buttonSpacing, barButtons, dragStartAction, dragEndAction} windowmap current_window event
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
  | MotionEvent {ev_window = w', ev_event_type = et, ev_y} <- event,
    et == motionNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      redrawWindow c (Just w == current_window) (Just ev_y) (DecorationWindow w')
  | CrossingEvent {ev_window = w', ev_event_type = et} <- event,
    et == leaveNotify,
    Just w <- M.lookupR (DecorationWindow w') windowmap =
      redrawWindow c (Just w == current_window) Nothing (DecorationWindow w')
  | otherwise = return ()
  where
    considerClick :: (ButtonAction a) => Int -> [BarButton a] -> CInt -> CInt -> Window -> X ()
    considerClick i ((BarButton _ _ _ action) : buttons) x y w
      | (i + 1) * fi buttonSpacing + i * fi buttonSize <= fi y && fi y <= (i + 2) * fi buttonSpacing + (i + 1) * fi buttonSize = runAction action w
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

redrawWindow :: WindowCardConfig a -> Bool -> Maybe CInt -> DecorationWindow -> X ()
redrawWindow WindowCardConfig {barSize, buttonSize, buttonSizeIncrease, buttonSpacing, barButtons, barColor, iconColor, inactiveButtonColor} is_current maybe_y (DecorationWindow w) = do
  d <- asks display
  gc <- io $ createGC d w
  io $ setGraphicsExposures d gc False

  colorBar <- stringToPixel d barColor
  colorIcon <- stringToPixel d iconColor
  colorGray <- stringToPixel d inactiveButtonColor

  forM_ (zip [0 ..] barButtons) \(i, BarButton color hoverColor icon onPress) -> do
    color' <- stringToPixel d color
    hoverColor' <- stringToPixel d hoverColor

    let x = fi $ (barSize - buttonSize) `div` 2
    let y = fi $ buttonSpacing * (i + 1) + fi buttonSize * i + 1

    let is_focused = case maybe_y of
          Just y' | fi y <= y' && y' <= fi y + fi buttonSize -> True
          _ -> False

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
