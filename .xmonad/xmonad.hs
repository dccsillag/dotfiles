-- __ __          __  __ __  __                           _
-- \ \\ \  _____  \ \/ /|  \/  |  ___   _ __    __ _   __| |
--  \ \\ \|_____|  \  / | |\/| | / _ \ | '_ \  / _` | / _` |
--  / // /|_____|  /  \ | |  | || (_) || | | || (_| || (_| |
-- /_//_/         /_/\_\|_|  |_| \___/ |_| |_| \__,_| \__,_|
--
--  @what My XMonad configuration.
--  @author Daniel Csillag (aka. dccsillag)
{-# OPTIONS_GHC -O2 #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE BlockArguments #-}

-- Imports.

import Control.Applicative ((<|>))
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Monoid (All(..))
import Control.Monad (guard, unless, when)
import Data.Aeson
import Data.ByteString.Lazy.UTF8 (fromString)
import System.Directory (doesFileExist)
import XMonad hiding ((|||))
import qualified XMonad.StackSet as W
import XMonad.Actions.Navigation2D
import XMonad.Actions.ShowText
import XMonad.Csillag.Commands
import XMonad.Csillag.Consts
import XMonad.Csillag.Externals
import XMonad.Csillag.Keys
import XMonad.Csillag.Layouts.FloatingWindowCard (placeFloatingCard, withFloatingWindowCards)
import XMonad.Csillag.Layouts.TreeLayout
import XMonad.Csillag.Layouts.WindowCard
import XMonad.Csillag.Scratchpads
import XMonad.Hooks.EwmhDesktops
import XMonad.Hooks.InsertPosition
import XMonad.Hooks.ManageDocks
import XMonad.Hooks.ManageHelpers (doFullFloat, isDialog, transientTo)
import XMonad.Hooks.Rescreen
import XMonad.Hooks.Place
import XMonad.Hooks.ServerMode (serverModeEventHookF)
import XMonad.Util.Cursor
import qualified XMonad.Util.Hacks as Hacks
import XMonad.Util.NamedActions
import XMonad.Util.NamedScratchpad
import qualified XMonad.Util.Rectangle as R
import XMonad.Util.XUtils (fi)
import XMonad.Util.SpawnOnce
import XMonad.Layout.LayoutCombinators ((|||))
import XMonad.Layout.IfMax
import XMonad.Layout.Spacing (spacingRaw, Border(..))
import XMonad.Layout.DraggingVisualizer
import XMonad.Layout.Maximize
import XMonad.Actions.ToggleFullFloat
import XMonad.Layout.BoringWindows hiding (Replace)
import XMonad.Layout.NoBorders

-- Things to do upon startup:
startup = do
  -- Start the compositor
  spawn compositorSpawn
  -- spawnOnce "kdeconnect-cli -l"
  -- spawnOnce "redshift"
  -- spawnOnce "/home/daniel/.local/scripts/zoom-autodevour.sh"
  -- spawnOnce "/home/daniel/.local/scripts/browser-screensharing-autohide.sh"
  spawnOnce "eww open bar-window"
  -- spawnOnce "polybar csillag"

  spawn "/home/daniel/.xmonad/on_start.sh"

  -- Set the default cursor to the left arrow/pointer (not the X).
  setDefaultCursor xC_left_ptr

rescreenConfig :: RescreenConfig
rescreenConfig =
  def
    { afterRescreenHook = do
        -- This runs after display configuration is changed (e.g., via xrandr)
        spawn "eww reload" -- reload the statusbar
        spawn "background-setter set", -- set a new desktop background
      randrChangeHook = do
        -- This runs after physical display changes, such as a display disconnect
        spawn "/home/daniel/.local/scripts/rescreen.sh" -- automatically setup screens via xrandr
    }

-- Center new floats on their parent, previous focus, or monitor, in that order.
placeNewFloat :: ManageHook
placeNewFloat = do
  w <- ask
  parent <- transientTo
  dialog <- isDialog
  (p, f, dialogRect) <- liftX $ withDisplay $ \d -> withWindowSet $ \ws -> do
    let anchor = maybe (pure Nothing) (windowAnchor d ws)
    p <- anchor parent
    f <- anchor (W.peek ws)
    rect <- if dialog || isJust parent
      then do
        (_, _, _, width, height, _, _) <- io $ getGeometry d w
        border <- asks (borderWidth . config)
        pure $ Just (Rectangle 0 0 (width + 2 * border) (height + 2 * border))
      else pure Nothing
    pure (p, f, rect)
  -- The float rules have run by the time this transformation is applied.
  doF $ \ws -> fromMaybe ws $ do
    initialTag <- W.findTag w ws
    let tag = maybe initialTag fst p
        screen = fromMaybe (W.current ws) (find ((== tag) . tagOf) (W.screens ws))
        bounds = screenRect (W.screenDetail screen)
        anchor = fromMaybe bounds (lookup tag (catMaybes [p, f]))
        (cx, cy) = R.center anchor
    rect <- dialogRect <|> (scaleRationalRect bounds <$> Map.lookup w (W.floating ws))
    -- Supply the anchor's center instead of the actual mouse position.
    let placed = purePlaceWindow (inBounds (underMouse (0.5, 0.5))) bounds [] (floor cx, floor cy) rect
    pure $ W.float w (placed `R.toRatio` bounds) (W.shiftWin tag w ws)
  where
    tagOf = W.tag . W.workspace
    windowAnchor d ws w = flip catchX (pure Nothing) $ do
      a <- io $ getWindowAttributes d w
      pure $ do
        tag <- W.findTag w ws
        guard (wa_map_state a == waIsViewable && any ((== tag) . tagOf) (W.screens ws))
        let bw = 2 * wa_border_width a
        pure (tag, Rectangle (fi $ wa_x a) (fi $ wa_y a)
                      (fi $ wa_width a + bw) (fi $ wa_height a + bw))

myXMonadConfig = do
  tempfileExists <- doesFileExist workspaceTempFile
  unless tempfileExists $ writeFile workspaceTempFile "."
  wkss <- lines <$> readFile workspaceTempFile
  return $
    toggleFullFloatEwmhFullscreen $ -- ewmhFullscreen $
      ewmh $
        Hacks.javaHack $
          withNavigation2DConfig myNavigation2DConfig $
            addDescrKeys' ((mod1Mask, xK_F1), \x -> writeFile "/tmp/xmonad-help.txt" (unlines $ showKm x) >> spawn (termRun "less /tmp/xmonad-help.txt")) myKeys $
              rescreenHook rescreenConfig $
                docks $
                  withFloatingWindowCards floatingWindowCardConfig $ def
                    { terminal = termSpawn,
                      modMask = mod4Mask, -- Super key
                      focusFollowsMouse = False,
                      normalBorderColor = "#282C33", -- "#cccccc"
                      focusedBorderColor = "#DDDDDD",
                      borderWidth = 0,
                      workspaces = wkss,
                      manageHook =
                          namedScratchpadManageHook myScratchpads -- Manage scratchpads
                          <+> placeNewFloat
                          <+> composeAll
                            [ className =? "feh" --> doFloat, -- Float `feh` windows
                              className =? "Sxiv" --> doFloat, -- Float `sxiv` windows
                              title =? "KDE Connect Daemon" --> doFullFloat, -- Full float KDEConnect pointer
                              className =? "Florence" --> doFloat, -- Float `florence` windows
                              className =? "Xmessage" --> doFloat -- Float `xmessage` windows
                            ]
                          <+> manageHook def, -- The default
                      layoutHook = {- desktopBackground () $ -} avoidStruts $ boringWindows $ normalLayout ||| fullLayout,
                      handleEventHook =
                        serverModeEventHookF "XMONAD_COMMAND" (flip whenJust commandHandler . decode . fromString)
                          <+> handleTimerEvent
                          <+> Hacks.windowedFullscreenFixEventHook
                          <+> Hacks.fixSteamFlicker,
                      startupHook = startup, -- (on startup)
                      mouseBindings = myMouse
                    }

normalLayout = {- desktopBackground (Just "/home/daniel/static/backgrounds/landscapes/golden-landscape.jpg") $ -} windowCard windowCardConfig $ draggingVisualizer $ maximize $ spacing' treeLayout
    where
        spacing' = spacingRaw False (Border gapsize' gapsize' gapsize' gapsize') True (Border gapsize gapsize gapsize gapsize) True

        gapsize = 8
        gapsize' = 6

floatingWindowCardConfig :: WindowCardConfig ButtonActions
floatingWindowCardConfig = windowCardConfig
    { barButtons = buttons CloseWindow ++ [tileButton]
                    ++ [b {button_onPress = ExpandFloatingWindow} | b <- buttons MaximizeWindow] }
  where
    buttons action = filter ((== action) . button_onPress) (barButtons windowCardConfig)
    tileButton = BarButton
        { button_color = "#dfc100"
        , button_hoverColor = "#ffe119"
        , button_icon = map (map (==1))
            [ [0,0,0,0,0]
            , [1,1,1,1,1]
            , [0,1,1,1,0]
            , [0,0,1,0,0]
            , [0,0,0,0,0]
            ]
        , button_onPress = ReturnToTree
        }

windowCardConfig :: WindowCardConfig ButtonActions
windowCardConfig =
        WindowCardConfig
            { barSize = 30
            , cardCornerRadius = 12 -- See WINDOWCARD.md for the matching Picom rule.
            , buttonSize = 12
            , buttonSizeIncrease = 0
            , buttonSpacing = 12
            , barButtons =
                [ BarButton
                    { button_color = "#c6002B"
                    , button_hoverColor = "#e6194B"
                    , button_icon = map (map (==1))
                        [ [1,0,0,0,1]
                        , [0,1,0,1,0]
                        , [0,0,1,0,0]
                        , [0,1,0,1,0]
                        , [1,0,0,0,1]
                        ]
                    , button_onPress = CloseWindow
                    }
                , BarButton
                    { button_color = "#dfc100"
                    , button_hoverColor = "#ffe119"
                    , button_icon = map (map (==1))
                        [ [0,0,0,0,0]
                        , [0,0,0,0,0]
                        , [1,1,1,1,1]
                        , [0,0,0,0,0]
                        , [0,0,0,0,0]
                        ]
                    , button_onPress = CollapseWindow
                    }
                , BarButton
                    { button_color = "#1c942b"
                    , button_hoverColor = "#3cb44b"
                    , button_icon = map (map (==1))
                        [ [0,0,1,1,1]
                        , [0,0,0,1,1]
                        , [1,0,0,0,1]
                        , [1,1,0,0,0]
                        , [1,1,1,0,0]
                        ]
                    , button_onPress = MaximizeWindow
                    }
                ]
            , barColor = "#000000"
            , iconColor = "#111111"
            , inactiveButtonColor = "#333333"
            , dragStartAction = PickWindow
            , dragEndAction = PlaceWindow
            }
fullLayout = noBorders Full

data ButtonActions = CloseWindow
                   | MaximizeWindow
                   | CollapseWindow
                   | ExpandFloatingWindow
                   | ReturnToTree
                   | PickWindow
                   | PlaceWindow
                   deriving (Eq, Show, Read)
instance ButtonAction ButtonActions where
    runAction CloseWindow w = killWindow w
    runAction MaximizeWindow w = focus w >> sendMessage (maximizeRestore w)
    runAction CollapseWindow w = focus w >> sendMessage (toggleCollapsed w)
    runAction ExpandFloatingWindow w = placeFloatingCard (barSize floatingWindowCardConfig) scratchpadRect w
    runAction ReturnToTree w = windows (W.sink w . W.focusWindow w)
    runAction PickWindow w = sendMessage $ pickOrPlace w
    runAction PlaceWindow w = do
        -- first, let's get the window under the cursor (if there is any)
        withDisplay \d -> do
            root <- asks theRoot
            (_, _, w', _, _, _, _, _) <- io $ queryPointer d root
            ws <- gets windowset
            let all_windows = W.index ws
            if (w `elem` all_windows) && (w' `elem` all_windows)
                then focus w' >> sendMessage (pickOrPlace w')
                else sendMessage (pickOrPlace w)

main :: IO ()
main = xmonad =<< myXMonadConfig

myNavigation2DConfig = def {defaultTiledNavigation = sideNavigationWithBias 1}
