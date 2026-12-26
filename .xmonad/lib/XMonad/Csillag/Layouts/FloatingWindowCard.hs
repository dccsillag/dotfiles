{-# LANGUAGE NamedFieldPuns #-}

module XMonad.Csillag.Layouts.FloatingWindowCard
  ( withFloatingWindowCards, mouseMoveFloatingCard, mouseResizeFloatingCard, placeFloatingCard ) where

import Control.Monad (filterM, forM, forM_, when)
import Data.Bimap (Bimap)
import qualified Data.Bimap as Bimap
import Data.Bits (bit)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Monoid (All (..))
import XMonad
import XMonad.Csillag.Layouts.WindowCard
import XMonad.Csillag.Layouts.WindowCardShape
import XMonad.Hooks.ManageHelpers (isFullscreen)
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.XUtils (fi)

data RailStyle = RailStyle {railWidth :: Int, cornerRadius :: Int}

-- The model supplies client rectangles. Keep only the last applied rail
-- rectangles here; a missing placement means the retained rail is hidden.
data CardPlacement = CardPlacement Rectangle (Dimension, Dimension) deriving (Eq)

data FloatingCards = FloatingCards
  { style :: RailStyle,
    floatingRails :: Bimap Window DecorationWindow,
    placements :: Map.Map Window CardPlacement,
    floatingShapes :: ShapeState,
    floatingFocus :: Maybe Window,
    visibleButtons :: Map.Map Window [Bool]
  }

instance ExtensionClass FloatingCards where
  initialValue = FloatingCards (RailStyle 0 0) Bimap.empty Map.empty emptyShapeState Nothing Map.empty

withFloatingWindowCards :: ButtonAction a => WindowCardConfig a -> (a -> Query Bool) -> XConfig l -> XConfig l
withFloatingWindowCards cardConfig showButton conf =
  conf
    { logHook = logHook conf >> syncFloatingCards cardConfig readButtons,
      handleEventHook = handleFloatingCards cardConfig readButtons <+> handleEventHook conf
    }
  where
    readButtons w = traverse (\b -> runQuery (showButton (button_onPress b)) w) (barButtons cardConfig)

buttonsFor :: Map.Map Window [Bool] -> Window -> [Bool]
buttonsFor buttons w = Map.findWithDefault (repeat True) w buttons

syncFloatingCards :: WindowCardConfig a -> (Window -> X [Bool]) -> X ()
syncFloatingCards cardConfig@WindowCardConfig {barSize, cardCornerRadius} readButtons = withWindowSet $ \ws -> do
  old <- XS.get
  let look = RailStyle barSize cardCornerRadius
      floats =
        [ (w, bounds, scaleRationalRect bounds rect)
          | barSize > 0,
            screen <- W.screens ws,
            let bounds = screenRect (W.screenDetail screen),
            w <- W.integrate' (W.stack (W.workspace screen)),
            Just rect <- [Map.lookup w (W.floating ws)]
        ]
  eligible <- withDisplay $ \d -> filterM (\(w, _, _) -> do
    transient <- io $ getTransientForHint d w
    fullscreen <- runQuery isFullscreen w
    pure (isNothing transient && not fullscreen)) floats
  rails <- syncRails cardConfig (floatingShapes old) (floatingRails old)
    [(w, railRectangle look rect) | (w, _, rect) <- eligible]
  buttons <- fmap Map.fromList $ forM eligible $ \(w, _, _) ->
    (,) w <$> maybe (readButtons w) pure (Map.lookup w (visibleButtons old))
  let focused = W.peek ws
      next = old
        { style = look,
          floatingRails = rails,
          floatingFocus = focused,
          visibleButtons = buttons,
          placements = Map.fromList [(w, p) | (w, bounds, rect) <- eligible, Just p <- [cardPlacement look bounds rect]]
        }
  applyPlacements True Nothing old next
  forM_ (Bimap.toList rails) $ \(w, rail) ->
    when (Map.member w (placements next) && (Just w == focused) /= (Just w == floatingFocus old)) $
      redrawWindow cardConfig (buttonsFor buttons w) (Just w == focused) Nothing rail

railRectangle :: RailStyle -> Rectangle -> Rectangle
railRectangle RailStyle {railWidth} (Rectangle x y _ h) = Rectangle (x - fi railWidth) y (fi railWidth) (max 1 h)

cardPlacement :: RailStyle -> Rectangle -> Rectangle -> Maybe CardPlacement
cardPlacement look bounds client@(Rectangle x _ w h)
  | rect_x rail >= rect_x bounds, x <= rect_x bounds + fi (rect_width bounds), w > 0, h > 0 =
      Just (CardPlacement rail (w, h))
  | otherwise = Nothing
  where
    rail = railRectangle look client

-- Reconcile both normal refreshes and gestures through the same renderer.
-- Only the latter have a client rectangle to apply: core has done it on refresh.
applyPlacements :: Bool -> Maybe (Window, Rectangle, Rectangle) -> FloatingCards -> FloatingCards -> X ()
applyPlacements restack clientChange old next = withDisplay $ \d -> do
  let rails = Bimap.toList (floatingRails next)
      before w = Map.lookup w (placements old)
      after w = Map.lookup w (placements next)
      newlyVisible w = isNothing (before w) && isJust (after w)
      updateRails = forM_ rails $ \(w, DecorationWindow rail) -> case after w of
        Just (CardPlacement rect _) -> do
          case before w of
            Just (CardPlacement previous _) -> configureRectangle d rail previous rect
            Nothing -> moveResizeWindow d rail (rect_x rect) (rect_y rect) (rect_width rect) (rect_height rect)
          when (restack || newlyVisible w) $
            -- CWSibling | CWStackMode, Below. Core's stack does not include our rails.
            configureWindow d rail (bit 5 .|. bit 6) (WindowChanges 0 0 0 0 0 w 1)
        Nothing -> when (isJust (before w)) $ unmapWindow d rail
  io $ case clientChange of
    Just (w, previous, rect) | rect_x rect < rect_x previous -> updateRails >> configureRectangle d w previous rect
    Just (w, previous, rect) -> configureRectangle d w previous rect >> updateRails
    Nothing -> updateRails
  let targets cards =
        [ (w, CardShape rail size)
          | (w, DecorationWindow rail) <- Bimap.toList (floatingRails cards),
            Just (CardPlacement _ size) <- [Map.lookup w (placements cards)]
        ]
      RailStyle width radius = style next
  shapes <- if targets old /= targets next
    then do
      clearCardShapes (floatingShapes old) [w | (w, _) <- rails, isJust (before w), isNothing (after w)]
      syncCardShapes radius (fi width) (targets next) (floatingShapes old)
    else pure (floatingShapes old)
  io $ forM_ rails $ \(w, DecorationWindow rail) -> when (newlyVisible w) $ mapWindow d rail
  XS.put next {floatingShapes = shapes}

configureRectangle :: Display -> Window -> Rectangle -> Rectangle -> IO ()
configureRectangle d w (Rectangle x y width height) (Rectangle x' y' width' height') =
  case ((x, y) /= (x', y'), (width, height) /= (width', height')) of
    (True, True) -> moveResizeWindow d w x' y' width' height'
    (True, False) -> moveWindow d w x' y'
    (False, True) -> resizeWindow d w width' height'
    (False, False) -> pure ()

handleFloatingCards :: ButtonAction a => WindowCardConfig a -> (Window -> X [Bool]) -> Event -> X All
handleFloatingCards cardConfig@WindowCardConfig {barSize, cardCornerRadius} readButtons event = do
  state@FloatingCards {floatingRails = rails, floatingShapes = shapes, floatingFocus = focused, visibleButtons = buttons} <- XS.get
  let dispatch choices = handleRailEvent cardConfig (buttonsFor choices) dragCard rails focused event
  restarting <- case event of
    ClientMessageEvent {ev_message_type = messageType} -> (== messageType) <$> getAtom "XMONAD_RESTART"
    _ -> pure False
  case event of
    _ | restarting -> do
      disposeCards shapes (Bimap.toList rails)
      XS.put (initialValue :: FloatingCards)
      pure (All True)
    ButtonEvent {ev_window = rail, ev_event_type = eventType, ev_button = button}
      | eventType == buttonPress, Just _ <- Bimap.lookupR (DecorationWindow rail) rails -> do
          when (button == button1) $ dispatch buttons
          pure (All False)
    PropertyEvent {ev_window = w, ev_atom = atom} | Bimap.member w rails -> do
      -- Named scratchpads can match on title as well as WM_CLASS.
      identityAtoms <- mapM getAtom ["WM_CLASS", "WM_NAME", "_NET_WM_NAME"]
      buttons' <- if atom `elem` identityAtoms
        then (\choices -> Map.insert w choices buttons) <$> readButtons w
        else pure buttons
      when (buttons' /= buttons) $ do
        XS.put state {visibleButtons = buttons'}
        dispatch buttons'
      pure (All True)
    _ -> do
      checked <- handleShapeTimer cardCornerRadius (fi barSize) shapes event
      case checked of
        Just shapes' -> XS.put state {floatingShapes = shapes'}
        Nothing -> dispatch buttons
      pure (All True)
  where
    dragCard w _ _ = focus w >> mouseMoveFloatingCard w

data Gesture = Move | Resize

mouseMoveFloatingCard, mouseResizeFloatingCard :: Window -> X ()
mouseMoveFloatingCard = dragFloatingCard Move mouseMoveWindow
mouseResizeFloatingCard = dragFloatingCard Resize mouseResizeWindow

-- A gesture updates W.floating and paints just that geometry, without a full
-- layout refresh. Resizes use pointer deltas and retain the client's size hints.
dragFloatingCard :: Gesture -> (Window -> X ()) -> Window -> X ()
dragFloatingCard gesture fallback client = do
  FloatingCards {floatingRails} <- XS.get
  withWindowSet $ \ws -> case floatPlacement client ws of
    Just (screen, start@(Rectangle x y w h)) | Bimap.member client floatingRails -> withDisplay $ \d -> do
      border <- asks (borderWidth . config)
      adjust <- case gesture of
        Move -> pure id
        Resize -> applySizeHints (fi border) <$> io (getWMNormalHints d client)
      press <- asks currentEvent
      (px, py) <- case press of
        Just ButtonEvent {ev_x_root, ev_y_root} -> pure (ev_x_root, ev_y_root)
        _ -> do
          root <- asks theRoot
          (_, _, _, rx, ry, _, _, _) <- io $ queryPointer d root
          pure (rx, ry)
      let update rx ry = do
            let dx = rx - fi px
                dy = ry - fi py
                grow old delta = outsideBorder (fi (max (1 :: Int) (fi old + fi delta)))
                outsideBorder n = max (2 * border + 1) n
                proposed = case gesture of
                  Move -> start {rect_x = x + dx, rect_y = y + dy}
                  Resize -> let (width, height) = adjust (grow w dx, grow h dy)
                             in Rectangle x y (outsideBorder width) (outsideBorder height)
            applyGesture client (W.screen screen) border proposed
      mouseDragFromRoot update $ do
        release <- asks currentEvent
        case release of
          Just ButtonEvent {ev_event_type = t, ev_x_root, ev_y_root} | t == buttonRelease -> update (fi ev_x_root) (fi ev_y_root)
          _ -> pure ()
        finishGesture client
    _ -> fallback client

applyGesture :: Window -> ScreenId -> Dimension -> Rectangle -> X ()
applyGesture client origin border rect = withWindowSet $ \ws ->
  whenJust (floatPlacement client ws) $ \(screen, previous) ->
    when (W.screen screen == origin && rect /= previous) $ do
      old <- XS.get
      let bounds = screenRect (W.screenDetail screen)
          next = old {placements = Map.alter (const (cardPlacement (style old) bounds rect)) client (placements old)}
          inside r = r {rect_width = max 1 (rect_width r - min (rect_width r) (2 * border)),
                        rect_height = max 1 (rect_height r - min (rect_height r) (2 * border))}
      when (Bimap.member client (floatingRails old)) $ do
        modifyWindowSet (W.float client (relativeRectangle bounds rect))
        applyPlacements False (Just (client, inside previous, inside rect)) old next

-- Only a change of screen needs a regular XMonad workspace/stack update.
finishGesture :: Window -> X ()
finishGesture client = withWindowSet $ \ws -> whenJust (floatPlacement client ws) $ \(origin, rect) -> do
  target <- pointScreen (rect_x rect) (rect_y rect)
  whenJust target $ \screen -> when (W.screen origin /= W.screen screen) $ do
    let bounds = screenRect (W.screenDetail screen)
        tag = W.tag (W.workspace screen)
    windows (W.float client (relativeRectangle bounds rect) . W.focusWindow client . W.shiftWin tag client)

relativeRectangle :: Rectangle -> Rectangle -> W.RationalRect
relativeRectangle (Rectangle sx sy sw sh) (Rectangle x y w h) =
  W.RationalRect (fi (x - sx) / fi sw) (fi (y - sy) / fi sh) (fi w / fi sw) (fi h / fi sh)

-- Apply the preset on the float's own screen, allowing room for its rail.
placeFloatingCard :: Int -> W.RationalRect -> Window -> X ()
placeFloatingCard barSize (W.RationalRect x y width height) client = withWindowSet $ \ws ->
  whenJust (floatPlacement client ws) $ \(screen, _) -> do
    let screenWidth = rect_width (screenRect (W.screenDetail screen))
        left = max x (fi barSize / fi screenWidth)
        room = x + width - left
    when (screenWidth > 0 && room > 0) $
      windows (W.float client (W.RationalRect left y room height) . W.focusWindow client)

type ClientScreen = W.Screen WorkspaceId (Layout Window) Window ScreenId ScreenDetail

floatPlacement :: Window -> WindowSet -> Maybe (ClientScreen, Rectangle)
floatPlacement client ws = do
  rect <- Map.lookup client (W.floating ws)
  tag <- W.findTag client ws
  screen <- find ((== tag) . W.tag . W.workspace) (W.screens ws)
  pure (screen, scaleRationalRect (screenRect (W.screenDetail screen)) rect)
