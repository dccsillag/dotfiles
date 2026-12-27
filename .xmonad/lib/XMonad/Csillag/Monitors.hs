{-# LANGUAGE NumericUnderscores #-}

module XMonad.Csillag.Monitors (withMonitors) where

import Control.Monad (foldM, forM, guard, unless, when)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Data.List (find, mapAccumL, nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Graphics.X11.Types (Connection, xRR_Connected, xRR_Disconnected)
import Graphics.X11.Xrandr
import System.IO.Error (tryIOError)
import System.Timeout (timeout)
import XMonad
import XMonad.Hooks.Rescreen
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.Run (runProcessWithInput)

data Output = Output
  { name :: String
  , connection :: Connection
  , primary :: Bool
  , rectangle :: Maybe Rectangle
  }

type Slots = Map.Map String ScreenId

data Monitors = Monitors (Maybe (Set.Set String)) Slots
instance ExtensionClass Monitors where
  initialValue = Monitors Nothing Map.empty

withMonitors :: X () -> XConfig l -> XConfig l
withMonitors refreshDesktop cfg = hooked { startupHook = startupHook hooked >> update }
  where
    update = reconcile refreshDesktop
    -- A hotplug may or may not also resize the root window.
    hooked = rescreenHook def
      { randrChangeHook = update
      , rescreenWorkspacesHook = pure update
      , rescreenDelay = pure 100_000
      } cfg

reconcile :: X () -> X ()
reconcile refreshDesktop = do
  Monitors previous oldSlots <- XS.get
  before <- readOutputs
  whenJust before $ \outputs -> do
    let seen = present outputs
        added = maybe Set.empty (seen `Set.difference`) previous
        starting = isNothing previous
    after <- enableOutputs oldSlots added outputs
    let live = sortOn (\(o, _) -> (not (starting && primary o), name o)) (activeOutputs after)
        retained = Map.restrictKeys oldSlots (present after)
        unnumbered = [name o | (o, _) <- live, Map.notMember (name o) retained]
        taken = Set.fromList (Map.elems retained)
        free = filter (`Set.notMember` taken) [S 0 ..]
        slots = retained `Map.union` Map.fromList (zip unnumbered free)
        -- Outputs with the same origin share a workspace; the lowest slot wins.
        screens = nubBy sameOrigin $ sortOn (\(_, slot, _) -> slot)
          [(name o, slot, r) | (o, r) <- live, Just slot <- [Map.lookup (name o) slots]]
    layout <- asks (layoutHook . config)
    withWindowSet $ \ws -> do
      let next = assignScreens layout starting oldSlots screens ws
      when (screenLayout next /= screenLayout ws) $ do
        windows (const next)
        refreshDesktop
    -- Leave connections that appeared mid-modeset for the next event.
    XS.put (Monitors (Just (Set.intersection seen (present after))) slots)
  where
    sameOrigin (_, _, a) (_, _, b) = (rect_x a, rect_y a) == (rect_x b, rect_y b)
    screenLayout = map (\s -> (W.screen s, W.screenDetail s, W.tag (W.workspace s))) . W.screens

activeOutputs :: [Output] -> [(Output, Rectangle)]
activeOutputs os = [(o, r) | o <- os, connection o /= xRR_Disconnected, Just r <- [rectangle o]]

present :: [Output] -> Set.Set String
present os = Set.fromList ([name o | o <- os, connection o == xRR_Connected] ++
                          [name o | (o, _) <- activeOutputs os])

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

-- Extend only for newly connected outputs. With no active output, any
-- connected output is a recovery candidate, in slot order if known.
enableOutputs :: Slots -> Set.Set String -> [Output] -> X [Output]
enableOutputs slots added outputs = foldM enable outputs candidates
  where
    candidates = sortOn (\n -> (Map.findWithDefault (S maxBound) n slots, n))
      [name o | o <- outputs, connection o == xRR_Connected, isNothing (rectangle o)]
    enable snapshot n = case activeOutputs snapshot of
      [] -> activate snapshot n ["--pos", "0x0"]
      live | Set.member n added -> activate snapshot n ["--right-of", snd (maximum (map rightEdge live))]
      _ -> pure snapshot
    rightEdge (o, Rectangle x _ width _) = (fromIntegral x + fromIntegral width :: Int, name o)

activate :: [Output] -> String -> [String] -> X [Output]
activate snapshot n placement
  | not (any eligible snapshot) = pure snapshot
  | otherwise = do
      -- Release stale CRTCs without switching off any connected output.
      let stale = concat [["--output", name o, "--off"] | o <- snapshot,
                            connection o == xRR_Disconnected, isJust (rectangle o)]
      result <- io $ timeout 2_000_000 $ tryIOError $
        runProcessWithInput "xrandr" (stale ++ ["--output", n, "--auto"] ++ placement) ""
      after <- fromMaybe snapshot <$> readOutputs
      unless (any ((== n) . name . fst) (activeOutputs after)) $
        trace $ "monitors: could not enable " ++ n ++ case result of
          Nothing -> " (xrandr timed out)"
          Just (Left err) -> ": " ++ show err
          Just (Right _) -> " (output still inactive)"
      pure after
  where
    eligible o = name o == n && connection o == xRR_Connected && isNothing (rectangle o)

-- Follow the connector's old ID, not its new one: a new connector can take
-- the slot of one removed in the very same event. At startup, adopt by geometry.
assignScreens :: Layout Window -> Bool -> Slots -> [(String, ScreenId, Rectangle)] -> WindowSet -> WindowSet
assignScreens layout starting oldSlots targets ws = case assigned of
  [] -> ws
  (_, first) : _ ->
    let focused = fromMaybe first (lookup (Just (W.screen (W.current ws))) assigned)
        others = [s | (_, s) <- assigned, W.screen s /= W.screen focused]
    in ws { W.current = focused, W.visible = others, W.hidden = parked ++ W.hidden ws }
  where
    old = W.screens ws
    oldScreen n r
      | starting = find ((== r) . screenRect . W.screenDetail) old
      | otherwise = Map.lookup n oldSlots >>= \slot -> find ((== slot) . W.screen) old

    (_, assigned) = mapAccumL attach blanks targets
    attach fresh (n, slot, r) = case oldScreen n r of
      Just s -> (fresh, (Just (W.screen s), screen (W.workspace s)))
      Nothing -> (tail fresh, (Nothing, screen (head fresh)))
      where screen workspace = W.Screen workspace slot (SD r)

    kept = [slot | (Just slot, _) <- assigned]
    parked = [W.workspace s | s <- old, W.screen s `notElem` kept]
    tags = Set.fromList (map W.tag (W.workspaces ws))
    blanks = [W.Workspace tag layout Nothing | i <- [(1 :: Integer)..],
                let tag = "Monitor " ++ show i, Set.notMember tag tags]
