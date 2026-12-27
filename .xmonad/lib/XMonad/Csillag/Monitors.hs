{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NumericUnderscores #-}

module XMonad.Csillag.Monitors (withMonitors, flashScreen) where

import Control.Monad (forM, guard, unless, void, when)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Data.Function (on)
import Data.List (find, mapAccumL, nub, sortOn, tails)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Foreign.C.Types (CInt(..), CULong(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Graphics.X11.Xrandr
import XMonad
import XMonad.Csillag.Layouts.WindowCardShape (roundedRectRows)
import XMonad.Hooks.Rescreen
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.Rectangle (intersects)
import XMonad.Util.Run (safeSpawn)
import XMonad.Util.Timer (TimerId, handleTimer, startTimer)
import XMonad.Util.XUtils (createNewWindow, deleteWindow, showWindow)

type Connector = String
type Assignments = Map.Map Connector ScreenId

data Monitors = Monitors
  { known :: Maybe (Set.Set Connector)
  , assignments :: Assignments
  , recheck :: Maybe TimerId
  , barriers :: [CULong]
  , screenFlash :: Maybe (TimerId, Window)
  }
instance ExtensionClass Monitors where
  initialValue = Monitors Nothing Map.empty Nothing [] Nothing

withMonitors :: X () -> XConfig l -> XConfig l
withMonitors refreshDesktop cfg = hooked
  { startupHook = startupHook hooked >> update
  , handleEventHook = handleEventHook hooked <+> timerHook
  }
  where
    -- A failed query or modeset may produce no further event. Allow one
    -- delayed retry, never a polling loop or a timer per notification.
    update = reconcile refreshDesktop $ do
      scheduled <- XS.gets recheck
      when (isNothing scheduled) $ do
        timer <- startTimer 1
        XS.modify (\s -> s { recheck = Just timer })
    timerHook e@ClientMessageEvent{} = do
      active <- XS.gets screenFlash
      whenJust active $ \(timer, frame) -> void $ handleTimer timer e $ do
        deleteWindow frame
        Nothing <$ XS.modify (\s -> s { screenFlash = Nothing })
      scheduled <- XS.gets recheck
      whenJust scheduled $ \timer -> void $ handleTimer timer e $ do
        XS.modify (\s -> s { recheck = Nothing })
        Nothing <$ reconcile refreshDesktop (pure ())
      pure mempty
    timerHook _ = pure mempty
    -- A hotplug may or may not also resize the root window.
    hooked = rescreenHook def
      { randrChangeHook = update
      , rescreenWorkspacesHook = pure update
      , rescreenDelay = pure 100_000
      } cfg

reconcile :: X () -> X () -> X ()
reconcile refreshDesktop retry = readOutputs >>= maybe retry apply
  where
    apply outputs = do
      previous <- XS.get
      -- Only commit what we actually saw, never what we requested. The
      -- modeset runs asynchronously and its RandR events bring us back here.
      let args = outputChanges (known previous) outputs
      layout <- asks (layoutHook . config)
      ws <- gets windowset
      let result = rescreenWorkspaces layout (assignments previous) (monitors outputs) ws
      unless (null args) $ safeSpawn "xrandr" args
      when (isNothing result || not (null args)) retry
      whenJust result $ \(ids, next) -> do
        let seen = knownOutputs (known previous) outputs
        bs <- if isNothing (known previous) || screenRects ws /= screenRects next
          then replaceBarriers (barriers previous) (screenRects next)
          else pure (barriers previous)
        XS.modify (\s -> s { known = Just seen, assignments = ids, barriers = bs })
        mapTouchscreens ids
        when (screenLayout next /= screenLayout ws) $ do
          windows (const next)
          refreshDesktop
    screenRects = sortOn (\r -> (rect_x r, rect_y r)) . map (screenRect . W.screenDetail) . W.screens
    screenLayout = map describe . sortOn W.screen . W.screens
    describe s = (W.screen s, W.screenDetail s, W.tag (W.workspace s))

-- Replace the previous flash immediately on rapid switches. Only the latest
-- timer can remove the new border.
flashScreen :: String -> X ()
flashScreen color = withDisplay $ \d -> do
  rect@(Rectangle _ _ w h) <- gets (screenRect . W.screenDetail . W.current . windowset)
  let thickness = 8
      inset = fromIntegral thickness
      hole = roundedRectRows 12 (w - 2 * thickness) (h - 2 * thickness)
  -- Without SHAPE the overlay would obscure the entire screen.
  supported <- io $ alloca $ \event -> alloca $ \err -> shapeQueryExtension d event err
  when (supported /= 0 && min w h > 2 * thickness) $ do
    previous <- XS.gets screenFlash
    whenJust previous (deleteWindow . snd)
    shadow <- getAtom "_COMPTON_SHADOW"
    frame <- createNewWindow rect Nothing color True
    io $ do
      setClassHint d frame $ ClassHint "xmonad-screen-flash" "xmonad"
      changeProperty32 d frame shadow cARDINAL propModeReplace [0]
      -- Subtract the center from ShapeBounding, then set ShapeInput to empty.
      withArrayLen hole $ \n rows -> shapeRectangles d frame 0 inset inset rows (fromIntegral n) 3 0
      shapeRectangles d frame 2 0 0 nullPtr 0 0 0
    timer <- startTimer 0.4
    XS.modify (\s -> s { screenFlash = Just (timer, frame) })
    showWindow frame

foreign import ccall unsafe "XShapeQueryExtension"
  shapeQueryExtension :: Display -> Ptr CInt -> Ptr CInt -> IO CInt

foreign import ccall unsafe "XShapeCombineRectangles"
  shapeRectangles :: Display -> Window -> CInt -> CInt -> CInt -> Ptr Rectangle -> CInt -> CInt -> CInt -> IO ()

-- XFixes barriers stop relative motion but allow explicit pointer warps.
foreign import ccall unsafe "XFixesQueryVersion"
  fixesVersion :: Display -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall unsafe "XFixesCreatePointerBarrier"
  createBarrier :: Display -> Window -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> Ptr CInt -> IO CULong
foreign import ccall unsafe "XFixesDestroyPointerBarrier"
  destroyBarrier :: Display -> CULong -> IO ()

replaceBarriers :: [CULong] -> [Rectangle] -> X [CULong]
replaceBarriers old screens = withDisplay $ \d -> do
  root <- asks theRoot
  io $ do
    mapM_ (destroyBarrier d) old
    version <- alloca $ \major -> alloca $ \minor -> do
      ok <- fixesVersion d major minor
      if ok == 0 then pure 0 else peek major
    if version < 5 then pure [] else
      forM (barrierEdges screens) $ \(x1, y1, x2, y2) ->
        createBarrier d root x1 y1 x2 y2 0 0 nullPtr

-- Only interior edges need barriers. Negative endpoints extend to infinity
-- in Xorg, so diagonal motion cannot escape at the outer desktop edges.
barrierEdges :: [Rectangle] -> [(CInt, CInt, CInt, CInt)]
barrierEdges [] = []
barrierEdges [_] = []
barrierEdges screens
  | or [intersects a b | a : rest <- tails screens, b <- rest] = []
  | otherwise = nub $ concatMap perimeter boxes
  where
    boxes = [(x, y, x + fromIntegral w, y + fromIntegral h) | Rectangle x y w h <- screens]
    maxX = maximum [r | (_, _, r, _) <- boxes]
    maxY = maximum [b | (_, _, _, b) <- boxes]
    start v = if v == 0 then -1 else fromIntegral v
    end v limit = if v == limit then -2 else fromIntegral v - 1
    perimeter (l, t, r, b) =
      [(x, start t, x, end b maxY) | i <- [l,r], i > 0, i < maxX, let x = fromIntegral i] ++
      [(start l, y, end r maxX, y) | i <- [t,b], i > 0, i < maxY, let y = fromIntegral i]

-- RandR output management ----------------------------------------------------

data Output = Output
  { name :: Connector
  , connection :: Connection
  , primary :: Bool
  , rectangle :: Maybe Rectangle
  }

readOutputs :: X (Maybe [Output])
readOutputs = withDisplay $ \d -> do
  root <- asks theRoot
  io $ runMaybeT $ do
    resources <- MaybeT (xrrGetScreenResourcesCurrent d root)
    mainOutput <- liftIO (xrrGetOutputPrimary d root)
    forM (xrr_sr_outputs resources) $ \output -> do
      info <- MaybeT (xrrGetOutputInfo d resources output)
      let crtc = xrr_oi_crtc info
      rect <- if crtc == 0 then pure Nothing else
        crtcRectangle <$> MaybeT (xrrGetCrtcInfo d resources crtc)
      pure $ Output (xrr_oi_name info) (xrr_oi_connection info) (output == mainOutput) rect
  where
    crtcRectangle c = do
      guard (xrr_ci_mode c /= 0)
      pure $ Rectangle (fromIntegral (xrr_ci_x c)) (fromIntegral (xrr_ci_y c))
                       (fromIntegral (xrr_ci_width c)) (fromIntegral (xrr_ci_height c))

activeOutputs :: [Output] -> [(Output, Rectangle)]
activeOutputs os = [(o, r) | o <- os, connection o /= xRR_Disconnected, Just r <- [rectangle o]]

-- Respect outputs already off at startup. A new connector remains eligible
-- for activation until we actually see it active.
knownOutputs :: Maybe (Set.Set Connector) -> [Output] -> Set.Set Connector
knownOutputs previous outputs = active `Set.union` maybe connected (Set.intersection connected) previous
  where
    active = Set.fromList (map (name . fst) (activeOutputs outputs))
    connected = Set.fromList [name o | o <- outputs, connection o == xRR_Connected]

-- Touch follows screen 0, not keyboard focus. A lone output may retain a
-- nonzero ID after unplugging. Only direct touch devices, never touchpads.
mapTouchscreens :: Assignments -> X ()
mapTouchscreens ids = whenJust target $ \output ->
  safeSpawn "sh" ["-c", script, "map-touchscreens", output]
  where
    target = case Map.toList ids of
      [(n, _)] -> Just n
      _ -> fst <$> Map.lookupMin (Map.filter (== 0) ids)
    script = unlines
      [ "xinput list --long | awk -F'id=' '"
      , "  /id=[0-9]+/ { id = /slave +pointer/ ? $2 + 0 : 0 }"
      , "  /Touch mode: direct/ && id { print id }"
      , "' | while read -r id; do xinput map-to-output \"$id\" \"$1\"; done"
      ]

-- One xrandr invocation, including for an unplug with no new outputs.
outputChanges :: Maybe (Set.Set Connector) -> [Output] -> [String]
outputChanges previous outputs = stale ++ concat (zipWith enable targets anchors)
  where
    stale = concat [["--output", name o, "--off"] | o <- outputs,
                     connection o == xRR_Disconnected, isJust (rectangle o)]
    inactive = sortOn (\o -> (not (primary o), name o))
      [o | o <- outputs, connection o == xRR_Connected, isNothing (rectangle o)]
    added = [name o | o <- inactive, Just seen <- [previous], Set.notMember (name o) seen]
    rightmost = case activeOutputs outputs of
      [] -> Nothing
      live -> Just $ snd $ maximum [(fromIntegral x + fromIntegral w :: Int, name o)
                                  | (o, Rectangle x _ w _) <- live]
    -- If all screens are off, recover even without a new connection.
    targets | isNothing rightmost && null added = take 1 (map name inactive)
            | otherwise = added
    anchors = rightmost : map Just targets
    enable n anchor = ["--output", n, "--auto"] ++ case anchor of
      Nothing -> ["--pos", "0x0"]
      Just a -> ["--right-of", a]

-- Logical screens -----------------------------------------------------------

-- Mirrored connectors share one screen. Remember all of them so unplugging
-- one member of a mirror does not discard the surviving screen's workspace.
data Monitor = Monitor
  { connectors :: [Connector]
  , isPrimary :: Bool
  , bounds :: Rectangle
  }

monitors :: [Output] -> [Monitor]
monitors = map combine . NE.groupBy ((==) `on` origin) . sortOn priority . activeOutputs
  where
    origin (_, r) = (rect_x r, rect_y r)
    priority pair@(o, _) = (origin pair, not (primary o), name o)
    combine group = Monitor
      { connectors = map (name . fst) (NE.toList group)
      , isPrimary = primary (fst (NE.head group))
      , bounds = snd (NE.head group)
      }

type OldScreen = W.Screen WorkspaceId (Layout Window) Window ScreenId ScreenDetail

-- On startup adopt XMonad's screens by geometry. Thereafter match by
-- connector only. Consume each old screen once, even when mirrors split.
matchScreens :: Assignments -> WindowSet -> [Monitor] -> ([OldScreen], [(Monitor, Maybe OldScreen)])
matchScreens old ws = mapAccumL match (sortOn W.screen (W.screens ws)) . sortOn (not . isPrimary)
  where
    match remaining m = case find (belongsTo m) remaining of
      Nothing -> (remaining, (m, Nothing))
      Just s -> (filter ((/= W.screen s) . W.screen) remaining, (m, Just s))
    belongsTo m s
      | Map.null old = screenRect (W.screenDetail s) == bounds m
      | otherwise = any (\n -> Map.lookup n old == Just (W.screen s)) (connectors m)

-- Reserve 0 for the current primary, retain other uncontested IDs, then
-- fill holes. A screen's old ID identifies its workspace, not its new ID.
assignScreenIds :: [(Monitor, Maybe OldScreen)] -> [(ScreenId, Monitor, Maybe OldScreen)]
assignScreenIds matches = fixed ++ zipWith number free unassigned
  where
    hasPrimary = any (isPrimary . fst) matches
    preferred m old
      | isPrimary m = Just 0
      | otherwise = do
          i <- W.screen <$> old
          guard (i /= 0 || not hasPrimary)
          pure i
    fixed = [(i, m, old) | (m, old) <- matches, Just i <- [preferred m old]]
    unassigned = [(m, old) | (m, old) <- matches, isNothing (preferred m old)]
    taken = Set.fromList [i | (i, _, _) <- fixed]
    free = filter (`Set.notMember` taken) [0..]
    number i (m, old) = (i, m, old)

rescreenWorkspaces :: Layout Window -> Assignments -> [Monitor] -> WindowSet -> Maybe (Assignments, WindowSet)
rescreenWorkspaces layout old live ws = do
  -- An empty snapshot during a modeset must not erase the last good mapping.
  screens <- NE.nonEmpty $ sortOn W.screen (kept ++ fresh)
  let focused = fromMaybe (NE.head screens) $ find ((== W.currentTag ws) . W.tag . W.workspace) screens
      others = filter ((/= W.screen focused) . W.screen) (NE.toList screens)
      hidden = filter (isJust . W.stack) (map W.workspace parked) ++ W.hidden ws
  pure (ids, ws { W.current = focused, W.visible = others, W.hidden = hidden })
  where
    (parked, matches) = matchScreens old ws live
    numbered = assignScreenIds matches
    ids = Map.fromList [(n, i) | (i, m, _) <- numbered, n <- connectors m]
    kept = [s { W.screen = i, W.screenDetail = SD (bounds m) } | (i, m, Just s) <- numbered]
    fresh = zipWith newScreen [(i, m) | (i, m, Nothing) <- numbered] unusedTags
    newScreen (i, m) tag = W.Screen (W.Workspace tag layout Nothing) i (SD (bounds m))
    tags = Set.fromList (map W.tag (W.workspaces ws))
    unusedTags = [tag | i <- [(1 :: Integer)..], let tag = "Monitor " ++ show i, Set.notMember tag tags]
