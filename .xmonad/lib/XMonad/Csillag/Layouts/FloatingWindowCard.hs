{-# LANGUAGE NamedFieldPuns #-}

module XMonad.Csillag.Layouts.FloatingWindowCard (withFloatingWindowCards, mouseMoveFloatingCard, placeFloatingCard) where

import Control.Monad (forM, forM_, guard, when)
import Data.Bimap (Bimap)
import qualified Data.Bimap as Bimap
import Data.Bits (bit)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Monoid (All (..))
import System.IO.Error (tryIOError)
import XMonad
import XMonad.Csillag.Layouts.WindowCard
import XMonad.Csillag.Layouts.WindowCardShape
import XMonad.Hooks.ManageHelpers (isFullscreen)
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.XUtils (fi)

data FloatingCards = FloatingCards
  { floatingRails :: Bimap Window DecorationWindow,
    floatingShapes :: ShapeState,
    floatingFocus :: Maybe Window,
    visibleButtons :: Map.Map Window [Bool]
  }

instance ExtensionClass FloatingCards where
  initialValue = FloatingCards Bimap.empty emptyShapeState Nothing Map.empty

withFloatingWindowCards :: ButtonAction a => WindowCardConfig a -> (a -> Query Bool) -> XConfig l -> XConfig l
withFloatingWindowCards cardConfig showButton conf =
  conf
    { logHook = logHook conf >> syncFloatingCards cardConfig readButtons,
      handleEventHook = handleFloatingCards cardConfig readButtons <+> handleEventHook conf
    }
  where
    readButtons = queryButtons cardConfig showButton

queryButtons :: WindowCardConfig a -> (a -> Query Bool) -> Window -> X [Bool]
queryButtons cardConfig showButton w = traverse (\b -> runQuery (showButton (button_onPress b)) w) (barButtons cardConfig)

buttonsFor :: Map.Map Window [Bool] -> Window -> [Bool]
buttonsFor buttons w = Map.findWithDefault (repeat True) w buttons

syncFloatingCards :: WindowCardConfig a -> (Window -> X [Bool]) -> X ()
syncFloatingCards cardConfig@WindowCardConfig {barSize, cardCornerRadius} readButtons = withWindowSet $ \ws -> withDisplay $ \d -> do
  FloatingCards oldRails shapes oldFocus oldButtons <- XS.get
  let visibleFloats =
        [ (w, screenRect (W.screenDetail screen))
          | screen <- W.screens ws,
            w <- W.integrate' (W.stack (W.workspace screen)),
            Map.member w (W.floating ws)
        ]
  desired <- fmap catMaybes $ forM visibleFloats $ \(w, screen) -> do
    -- A client may already be gone while its DestroyNotify is still queued.
    attrs <- io $ tryIOError (getWindowAttributes d w)
    case either (const Nothing) (cardGeometry barSize screen) attrs of
      Nothing -> pure Nothing
      Just geometry -> do
        eligible <- eligibleForCard d w
        pure $ if eligible then Just (w, geometry) else Nothing

  rails <- syncRails cardConfig shapes oldRails [(w, rect) | (w, (rect, _)) <- desired]
  let placements = [(w, rail, rect, size) | (w, (rect, size)) <- desired, Just rail <- [Bimap.lookup w rails]]
  forM_ placements $ \(w, rail, Rectangle x y width height, _) -> io $ do
    -- Core has already stacked the clients. Place each rail relative to its
    -- own client, not above the entire floating layer.
    -- X11's CWSibling and CWStackMode masks and Below mode aren't in X11's bindings.
    let placementMask = cWX .|. cWY .|. cWWidth .|. cWHeight .|. bit 5 .|. bit 6
        below = 1
    configureWindow d (xwin rail) (fi placementMask) $
      WindowChanges (fi x) (fi y) (fi width) (fi height) 0 w below
  shapes' <- syncCardShapes cardCornerRadius (fi barSize) [(w, CardShape (xwin rail) size) | (w, rail, _, size) <- placements] shapes
  -- Resolve conditional buttons once per rail, not on every hover or layout refresh.
  buttons <- fmap Map.fromList $ forM placements $ \(w, _, _, _) ->
    (,) w <$> maybe (readButtons w) pure (Map.lookup w oldButtons)
  let focused = W.peek ws
  forM_ placements $ \(w, rail, _, _) -> do
    when (Bimap.notMember w oldRails) $ io $ mapWindow d (xwin rail)
    when ((Just w == focused) /= (Just w == oldFocus)) $
      redrawWindow cardConfig (buttonsFor buttons w) (Just w == focused) Nothing rail
  XS.put $ FloatingCards rails shapes' focused buttons

cardGeometry :: Int -> Rectangle -> WindowAttributes -> Maybe (Rectangle, (Dimension, Dimension))
cardGeometry barSize screen attrs = do
  let left = wa_x attrs - fi barSize
      top = wa_y attrs
      width = wa_width attrs
      height = wa_height attrs
      border = wa_border_width attrs
  guard $ barSize > 0 && width > 0 && height > 0 && wa_map_state attrs == waIsViewable
  -- Don't move the client or spill the rail onto a neighbouring monitor.
  guard $ left >= fi (rect_x screen) && wa_x attrs <= fi (rect_x screen) + fi (rect_width screen)
  pure (Rectangle (fi left) (fi top) (fi barSize) (fi (height + 2 * border)), (fi width, fi height))

eligibleForCard :: Display -> Window -> X Bool
eligibleForCard d w = do
  transient <- io $ getTransientForHint d w
  fullscreen <- runQuery isFullscreen w
  pure $ isNothing transient && not fullscreen

handleFloatingCards :: ButtonAction a => WindowCardConfig a -> (Window -> X [Bool]) -> Event -> X All
handleFloatingCards cardConfig@WindowCardConfig {barSize, cardCornerRadius} readButtons event = do
  state@(FloatingCards rails shapes focused buttons) <- XS.get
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
    PropertyEvent {ev_window = w, ev_atom = atom} | Just rail <- Bimap.lookup w rails -> do
      -- Named scratchpads can match on title as well as WM_CLASS.
      identityAtoms <- mapM getAtom ["WM_CLASS", "WM_NAME", "_NET_WM_NAME"]
      buttons' <- if atom `elem` identityAtoms
        then (\choices -> Map.insert w choices buttons) <$> readButtons w
        else pure buttons
      when (buttons' /= buttons) $ do
        XS.put state {visibleButtons = buttons'}
        withDisplay $ \d -> io $ clearWindow d (xwin rail)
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

-- During a drag, move the pair without a layout refresh between the moves.
-- Let XMonad record the final float rectangle and choose its screen on release.
mouseMoveFloatingCard :: Window -> X ()
mouseMoveFloatingCard client = do
  FloatingCards {floatingRails = rails} <- XS.get
  case Bimap.lookup client rails of
    Nothing -> mouseMoveWindow client
    Just rail -> withDisplay $ \d -> withWindowAttributes d client $ \clientAttrs ->
      withWindowAttributes d (xwin rail) $ \railAttrs -> do
        root <- asks theRoot
        event <- asks currentEvent
        (pointerX, pointerY) <- case event of
          Just ButtonEvent {ev_event_type = t, ev_x_root = x, ev_y_root = y} | t == buttonPress -> pure (x, y)
          _ -> do
            (_, _, _, x, y, _, _, _) <- io $ queryPointer d root
            pure (x, y)
        let startX = fi (wa_x clientAttrs)
            startY = fi (wa_y clientAttrs)
            offsetX = fi (wa_x railAttrs - wa_x clientAttrs)
            offsetY = fi (wa_y railAttrs - wa_y clientAttrs)
        lastPosition <- io $ newIORef (startX, startY)
        let movePair x y = do
              FloatingCards {floatingRails = currentRails} <- XS.get
              let clientX = startX + x - fi pointerX
                  clientY = startY + y - fi pointerY
                  moveClient = moveWindow d client clientX clientY
                  moveRail = whenJust (Bimap.lookup client currentRails) $ \currentRail ->
                    moveWindow d (xwin currentRail) (clientX + offsetX) (clientY + offsetY)
              io $ do
                previous@(previousX, _) <- readIORef lastPosition
                when ((clientX, clientY) /= previous) $ do
                  -- Move the leading half first so neither move covers the old rail.
                  if clientX < previousX then moveRail >> moveClient else moveClient >> moveRail
                  writeIORef lastPosition (clientX, clientY)
                  flush d
        mouseDragFromRoot
          (\x y -> whenX stillVisible $ movePair x y)
          (whenX stillVisible $ do
            release <- asks currentEvent
            case release of
              -- XMonad can coalesce the last motion before release.
              Just ButtonEvent {ev_event_type = t, ev_x_root = x, ev_y_root = y} | t == buttonRelease -> movePair (fi x) (fi y)
              _ -> pure ()
            commitFloatingDrag client rail (fi (wa_width railAttrs)))
  where
    stillVisible = withWindowSet $ \ws -> do
      let visibleTags = map (W.tag . W.workspace) (W.screens ws)
      pure $ Map.member client (W.floating ws) && maybe False (`elem` visibleTags) (W.findTag client ws)

-- Apply the preset on the float's own screen. On narrow screens, reserve
-- the rail's width without moving the preset's right edge.
placeFloatingCard :: Int -> W.RationalRect -> Window -> X ()
placeFloatingCard barSize (W.RationalRect x y width height) client = withWindowSet $ \ws ->
  when (Map.member client (W.floating ws)) $ whenJust (visibleClientScreen client ws) $ \screen -> do
    let screenWidth = rect_width (screenRect (W.screenDetail screen))
        left = max x (fromIntegral barSize / fromIntegral screenWidth)
        room = x + width - left
    when (screenWidth > 0 && room > 0) $
      windows (W.float client (W.RationalRect left y room height) . W.focusWindow client)

visibleClientScreen :: Window -> WindowSet -> Maybe (W.Screen WorkspaceId (Layout Window) Window ScreenId ScreenDetail)
visibleClientScreen client ws = do
  tag <- W.findTag client ws
  find ((== tag) . W.tag . W.workspace) (W.screens ws)

-- Save the position without touching the X11 windows when the drag has
-- already put both in place. Only a drop that needs reconciliation refreshes.
commitFloatingDrag :: Window -> DecorationWindow -> Int -> X ()
commitFloatingDrag client rail barSize = do
  (target, rect) <- floatLocation client
  origin <- withWindowSet $ pure . visibleClientScreen client
  FloatingCards {floatingRails = rails} <- XS.get
  saveOnly <- case origin of
    Just screen | W.screen screen == target, Bimap.lookup client rails == Just rail ->
      withDisplay $ \d -> do
        let bounds = screenRect (W.screenDetail screen)
        attrs <- io $ tryIOError (getWindowAttributes d client)
        case attrs of
          Right a | isJust (cardGeometry barSize bounds a),
                    clientBounds a == scaleRationalRect bounds rect -> eligibleForCard d client
          _ -> pure False
    _ -> pure False
  if saveOnly then modifyWindowSet (W.float client rect) else float client
  where
    clientBounds a =
      let border = 2 * wa_border_width a
       in Rectangle (fi (wa_x a)) (fi (wa_y a)) (fi (wa_width a + border)) (fi (wa_height a + border))
