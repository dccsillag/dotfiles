{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module XMonad.Csillag.Keys
  ( myKeys,
    myMouse,
    localWindowGo,
    atopNextWorkspace,
    exportMenuManifest,
  )
where

import Control.Concurrent
import Control.Exception (finally)
import Control.Monad
import Data.Char (isDigit, toLower)
import Data.List (intercalate, isPrefixOf, stripPrefix)
import qualified Data.Map as M
import Data.Maybe (catMaybes)
import System.Directory (listDirectory, renameFile)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.Exit
import System.IO (hClose, hPutStr)
import XMonad hiding (config, keys, description)
import XMonad.Actions.CopyWindow
import XMonad.Actions.DynamicWorkspaces
import XMonad.Actions.GridSelect
import XMonad.Actions.Navigation2D
import XMonad.Actions.TiledWindowDragging
import XMonad.Actions.Warp
import XMonad.Csillag.Consts
import XMonad.Csillag.Externals
import XMonad.Csillag.Monitors (flashScreen)
import XMonad.Csillag.Layouts.FloatingWindowCard (mouseMoveFloatingCard, mouseResizeFloatingCard)
import XMonad.Csillag.Scratchpads
import XMonad.Csillag.Layouts.TreeLayout
import XMonad.Hooks.ManageDocks
import XMonad.Layout.LayoutCombinators (JumpToLayout (..))
import XMonad.Layout.Maximize
import XMonad.Actions.ToggleFullFloat
import XMonad.Prompt (XPConfig, mkComplFunFromList')
import XMonad.Prompt.Input
import XMonad.Prompt.Pass
import XMonad.Prompt.Ssh
import qualified XMonad.StackSet as W
import XMonad.Util.EZConfig
import XMonad.Util.NamedScratchpad
import XMonad.Util.Run
import XMonad.Util.WindowProperties
import XMonad.Util.Dmenu

myKeys :: XConfig l -> M.Map (KeyMask, KeySym) (X ())
myKeys config = mkKeymap config
  [(shortcut, runAction action) | (_, bindings) <- myKeyGroups, (shortcut, action) <- bindings]

data MenuPage = Programs | Scratchpads | System
    deriving Show
data MenuEntry = MenuEntry { menuPage :: MenuPage, menuGroup :: Int, menuIcon :: String, menuLabel :: String }
data NamedAction = NamedAction { description :: String, runAction :: X (), menuEntry :: Maybe MenuEntry }
addName :: String -> X () -> NamedAction
addName desc action = NamedAction desc action Nothing
inMenu :: MenuPage -> Int -> String -> String -> NamedAction -> NamedAction
inMenu page group icon label action = action { menuEntry = Just $ MenuEntry page group icon label }

myKeyGroups :: [(String, [(String, NamedAction)])]
myKeyGroups =
    [ ("Core",
      [ ("M-S-/", inMenu System 2 "\xf02d6" "Show XMonad keybindings" $ addName "Show keybindings" showKeybindings),
      ("M-r", inMenu System 2 "\xf35e" "Restart XMonad" $ addName "Restart XMonad" $ spawn "xmonad --restart"),
      ("M-S-9", addName "Kill the compositor" $ spawn compositorKill),
      ("M-S-0", addName "Start the compositor" $ spawn compositorSpawn),
      ("M-S-8", addName "Restart quickshell" $ spawn "sh -c 'qs kill && qs'")
      -- , ("M-<Space>", addName "Change keyboard" changeKeyboard)
      ]),
      ("Directional Keys",
      [ ("M-h", addName "Focus window to the left" $ localWindowGo L),
      ("M-j", addName "Focus window below" $ localWindowGo D),
      ("M-k", addName "Focus window above" $ localWindowGo U),
      ("M-l", addName "Focus window to the right" $ localWindowGo R),
      ("M-S-h", addName "Move window to the left" $ windowSwap L False),  -- FIXME
      ("M-S-j", addName "Move window down" $ windowSwap D False),         -- FIXME
      ("M-S-k", addName "Move window up" $ windowSwap U False),           -- FIXME
      ("M-S-l", addName "Move window to the right" $ windowSwap R False) -- FIXME
      ]),
      ("Launchers",
      [ ("M-n M-n", inMenu Programs 0 "\xf03a" "See all programs" $ addName "Open shell prompt" $ spawn "rofi -show drun -matching fuzzy -show-icons -markup"),
      ("M-n M-o", inMenu Programs 0 "\xf002" "Open a file" $ addName "Open a file" $ spawn "rofi-files"),
      ("M-n M-t", inMenu Programs 1 "\xe795" "Terminal" $ addName "Spawn a terminal" $ spawn termSpawn),
      ("M-n M-S-t", inMenu Programs 1 "\xe795" "SSH.." $ addName "Spawn a terminal with SSH" $ spawn "rofi -show ssh -matching fuzzy"),
      ("M-n M-f", inMenu Programs 1 "\xf07b" "File manager" $ addName "Spawn a file manager" $ spawn filemanagerSpawn),
      ("M-n M-b", inMenu Programs 1 "\xf059f" "Browser" $ addName "Spawn a browser" $ spawn browserSpawn),
      ("M-n M-S-b", inMenu Programs 1 "\xf059f" "Browser (Private)" $ addName "Spawn a private browser" $ spawn browserSpawnPrivate),
      ("M-n M-v", inMenu Programs 2 "\xe62b" "Editor" $ addName "Spawn an editor" $ spawn texteditorSpawn),
      ("M-n M-a", inMenu Programs 2 "\xf51b" "AI agent" $ addName "Spawn an AI agent" $ spawn agentSpawn),
      ("M-n M-w", inMenu Programs 2 "\xf0f49" "Notebook" $ addName "Spawn a notebook" $ spawn "rnote"),
      ("M-n M-r", inMenu Programs 2 "\xf1ec" "Calculator" $ addName "Spawn a calculator" $ spawn calculatorSpawn),
      ("M-n M-c", inMenu Programs 2 "\xf0100" "Camera" $ addName "Spawn a camera view" $ spawn camviewSpawn)
      ]),
      ("Floating Windows",
      [ ("M-f M-t", addName "Tile floating window" $ withFocused $ windows . W.sink),
      ("M-f M-s", addName "Float window as a scratchpad" $ withFocused $ windows . flip W.float scratchpadRect)
      ]),
      ("Close Windows",
      [ ("M-x M-x", addName "Close window" kill1),
      ("M-x M-d", addName "Close program" kill),
      ("M-x M-c", addName "Close copy" killCopy)
      ]),
      ("Screens (Xinerama)",
      [ ("M-1", addName "Focus on 1st screen" $ goToScreen 0),
      ("M-2", addName "Focus on 2nd screen" $ goToScreen 1),
      ("M-3", addName "Focus on 3rd screen" $ goToScreen 2),
      ("M-S-1", addName "Send window to 1st screen" $ sendToScreen 0),
      ("M-S-2", addName "Send window to 2nd screen" $ sendToScreen 1),
      ("M-S-3", addName "Send window to 3rd screen" $ sendToScreen 2),
      ("M-C-1", addName "Toggle to full screen on 1st screen" $ sendToScreen 0 >> withFocused toggleFullFloat),
      ("M-C-2", addName "Toggle to full screen on 2nd screen" $ sendToScreen 1 >> withFocused toggleFullFloat),
      ("M-C-3", addName "Toggle to full screen on 3rd screen" $ sendToScreen 2 >> withFocused toggleFullFloat)
      ]),
      ("Workspaces",
      [ ("M-w M-r", addName "Rename workspace" $ rofi "Rename to" Nothing "new workspace name" [] ?+ renameWorkspaceByName),
      ("M-w M-d", addName "Delete workspace" $ removeEmptyWorkspaceAfter $ atopNextWorkspace (\w -> W.view $ W.tag w)),
      ("M-w M-g", addName "Go to workspace" $ promptWorkspaces "Go to" Nothing ?+ (\x -> addHiddenWorkspace x >> windows (W.view x))),
      ("M-w M-s", addName "Send to workspace" $ promptWorkspaces "Send to" Nothing ?+ (\x -> addHiddenWorkspace x >> windows (W.shift x))),
      ("M-w M-C-g", addName "Send&Go to workspace" $ promptWorkspaces "Send&Go to" Nothing ?+ (\x -> addHiddenWorkspace x >> windows (W.shift x) >> windows (W.view x))),
      ("M-w M-S-c", addName "Send copy to workspace" $ promptWorkspaces "Send copy to" Nothing ?+ (\x -> addHiddenWorkspace x >> windows (copy x))),
      ("M-w M-c", addName "Send&Go copy to workspace" $ promptWorkspaces "Send&Go copy to" Nothing ?+ (\x -> addHiddenWorkspace x >> windows (copy x) >> windows (W.view x))),
      ("M-6", addName "Switch with last workspace" $ atopNextWorkspace (\w -> W.view $ W.tag w))
      ]),
      ("Layouts & Layout Messages",
      [ ("M-;", addName "Cycle to next layout" $ sendMessage NextLayout),
      ("M-S-;", addName "Toggle true fullscreen" $ withFocused toggleFullFloat),
      ("M-<Return>", addName "Toggle magnifier" $ withFocused $ sendMessage . maximizeRestore),
      ("M-t", addName "Pick or place a window" $ withFocused $ sendMessage . pickOrPlace),
      ("M-c", addName "Collapse or decollapse a window" $ withFocused $ sendMessage . toggleCollapsed)
      ]),
      ("Scratchpads",
      [ ("M-s M-b", inMenu Scratchpads 0 "\xf0379" "System monitor" $ addName "Toggle scratchpad 'sysmon'" $ namedScratchpadAction myScratchpads "sysmon"),
      ("M-s M-a", inMenu Scratchpads 0 "\xf057e" "Audio settings" $ addName "Toggle scratchpad 'audio'" $ namedScratchpadAction myScratchpads "audio"),
      ("M-s M-S-a", inMenu Scratchpads 0 "\xf057e" "Galaxy Buds settings" $ addName "Toggle scratchpad 'galaxybuds'" $ namedScratchpadAction myScratchpads "galaxybuds"),
      ("M-s M-q", inMenu Scratchpads 1 "\xe795" "Terminal" $ addName "Toggle scratchpad 'terminal'" $ namedScratchpadAction myScratchpads "terminal"),
      ("M-s M-c", inMenu Scratchpads 1 "\xf00ed" "Calendar" $ addName "Toggle scratchpad 'calendar'" $ namedScratchpadAction myScratchpads "calendar"),
      ("M-s M-S-m", inMenu Scratchpads 1 "\xf001" "Deezer" $ addName "Toggle scratchpad 'deezer'" $ namedScratchpadAction myScratchpads "deezer"),
      ("M-s M-t", inMenu Scratchpads 1 "\xf0ae" "TODOs" $ addName "Toggle scratchpad 'todos'" $ namedScratchpadAction myScratchpads "todos"),
      ("M-s M-l", inMenu Scratchpads 1 "\xf1d8" "LocalSend" $ addName "Toggle scratchpad 'localsend'" $ namedScratchpadAction myScratchpads "localsend"),
      ("M-s M-s", inMenu Scratchpads 2 "\xe8a4" "Slack" $ addName "Toggle scratchpad 'slack'" $ namedScratchpadAction myScratchpads "slack"),
      ("M-s M-d", inMenu Scratchpads 2 "\xf1ff" "Discord" $ addName "Toggle scratchpad 'discord'" $ namedScratchpadAction myScratchpads "discord"),
      ("M-s M-w", inMenu Scratchpads 2 "\xf232" "WhatsApp" $ addName "Toggle scratchpad 'whatsapp'" $ namedScratchpadAction myScratchpads "whatsapp"),
      ("M-s M-g", inMenu Scratchpads 2 "\xf0ede" "Google Chat" $ addName "Toggle scratchpad 'googlechat'" $ namedScratchpadAction myScratchpads "googlechat"),
      ("M-s M-e", inMenu Scratchpads 2 "\xf01ee" "Email" $ addName "Toggle scratchpad 'mail'" $ namedScratchpadAction myScratchpads "mail"),
      ("M-s M-m", inMenu Scratchpads 2 "\xed5a" "Element" $ addName "Toggle scratchpad 'element'" $ namedScratchpadAction myScratchpads "element")
      ]),
      ("Passwords",
      [ ("M-p M-p", addName "Get a password" $ spawn "rofi-rbw -t password")
      ]),
      ("Screenshots",
      [ ("M-y M-s", addName "Yank the whole screen" $ spawn scrotScreen),
      ("M-y M-f", addName "Yank the current window" $ spawn scrotThiswindow),
      ("M-y M-r", addName "Yank a region of the screen" $ spawn scrotRegion)
      ]),
      ("Background",
      [ ("M-b M-r", addName "Set a random background" $ spawn ".xmonad/background-setter.sh set"),
      ("M-b M-a", addName "Automatically set a random background every 1h" $ spawn ".xmonad/background-setter.sh auto"),
      ("M-b M-b", addName "Change background" $ spawn ".xmonad/background-setter.sh choose")
      ]),
      ("System",
      [ ("M-q M-S-b", inMenu System 0 "\xf0d90" "Blank the screen" $ addName "Blank the screen" $ spawn "sleep 0.5; xset dpms force off"),
      ("M-q M-l", inMenu System 0 "\xf023" "Lock" $ addName "Lock" $ spawn "dm-tool lock"),
      ("M-q M-S-q", inMenu System 1 "\xf0343" "Log out" $ addName "Log out" $ io exitSuccess),
      ("M-q M-S-s", inMenu System 1 "\xf0904" "Suspend" $ addName "Suspend" $ spawn "systemctl suspend"),
      -- ("M-q M-S-h", inMenu System 1 "\xf0904" "Hibernate" $ addName "Hibernate" $ spawn "systemctl hibernate"),
      ("M-q M-S-p M-S-o", inMenu System 1 "\xf011" "Shut down" $ addName "Shut down" $ spawn "shutdown -h 0"),
      ("M-q M-S-p M-S-r", inMenu System 1 "\xead2" "Reboot" $ addName "Reboot" $ spawn "reboot"),
      ("M-q M-d", addName "Toggle 'do not disturb'" $ spawn "qs ipc call notifications toggleDnd"),
      -- ("M-q M-w", addName "Manage Wi-Fi" $ spawn "rofi-network-manager"),
      ("M-q M-b", addName "Manage Bluetooth" $ spawn "rofi-bluetooth -i")
      ]),
      ("Notifications",
      [ ("M-S-n M-S-c", addName "Close notification" $ spawn "qs ipc call notifications dismiss"),
      ("M-S-n M-c", addName "Close all notifications" $ spawn "qs ipc call notifications dismissAll"),
      ("M-S-n M-S-a", addName "Do the default notification action" $ spawn "qs ipc call notifications invokeDefault")
      ]),
      ("Panels",
      [ ("M-q M-s", addName "Toggle system panel (left of the statusbar)" $ quickshell "panels system"),
      ("M-q M-w", addName "Toggle workspaces panel (right of the statusbar)" $ quickshell "panels workspaces"),
      ("M-q M-<Space>", addName "Toggle clock panel (middle of the statusbar)" $ quickshell "panels clock"),
      ("M-q M-n", addName "Toggle notifications panel (middle of the statusbar)" $ quickshell "notifications history")
      ]),
      -- Mouse actions (disabled):
      -- ("Mouse Actions", [("M-C-S-m", addName "Open mouse actions gridselect" mouseActionsGridSelect)]),
      ("Media & Brightness",
      [ ( "M-<Right>", addName "Raise brightness" $ spawn "brightnessctl set +5%" >> spawnBrightnessOSD),
      ( "M-<Left>", addName "Lower brightness" $ spawn "brightnessctl set 5%-" >> spawnBrightnessOSD),
      ( "M-<Up>", addName "Raise volume" $ spawn ("pamixer -i 2; paplay " ++ volumeChangeSound) >> spawnVolumeOSD),
      ( "M-<Down>", addName "Lower volume" $ spawn ("pamixer -d 2; paplay " ++ volumeChangeSound) >> spawnVolumeOSD),
      ( "M-*", addName "Toggle mute" $ spawn ("pamixer -t; paplay " ++ volumeChangeSound) >> spawnVolumeOSD),
      ("M-C-v", addName "Play test sound" $ spawnVolumeOSD >> spawn ("paplay " ++ volumeChangeSound)),
      ("M-C-m", addName "Move cursor to the edge of the screen" $ banishScreen LowerLeft),
      ("M-/", addName "Play/pause player" $ spawn "playerctl play-pause" >> spawnPlayPauseOSD)
      ])
    ]

showKeybindings :: X ()
showKeybindings = do
  input <- spawnPipeWithUtf8Encoding $
    "rofi -dmenu -sync -i -markup-rows -p 'XMonad keys' -theme-str '"
      ++ shortcutTheme ++ "' >/dev/null"
  io $ hPutStr input (unlines rows) `finally` hClose input
  where
    groups =
      [ (title, [(prettyShortcut shortcut, description action) | (shortcut, action) <- bindings])
      | (title, bindings) <- myKeyGroups
      ]
    width = maximum (0 : [length shortcut | (_, entries) <- groups, (shortcut, _) <- entries])
    rows = concatMap renderGroup groups
    renderGroup (title, entries) =
      -- The searchable text is empty; the display label is only shown when browsing.
      ("<b></b>\NULdisplay\US<b>" ++ escapeMarkup title ++ "</b>\USnonselectable\UStrue\USactive\UStrue")
        : [ "<tt><b>" ++ escapeMarkup shortcut
              ++ replicate (width - length shortcut + 3) '\x00a0'
              ++ "</b></tt>" ++ escapeMarkup desc ++ "\NULmeta\US" ++ title
          | (shortcut, desc) <- entries
          ]

shortcutTheme :: String
shortcutTheme = unlines
  [ "element normal active, element alternate active { text-color: @bg1; }"
  , "element selected normal { background-color: @bg3; text-color: @fg1; }"
  , "element selected active { background-color: @bg3; text-color: @bg1; }"
  ]

prettyShortcut :: String -> String
prettyShortcut = intercalate " → " . map prettyChord . words
  where
    prettyChord "S-/" = "?" -- Shift+/ on the US layout
    prettyChord chord
      | Just key <- stripPrefix "M-" chord = "Super+" ++ prettyChord key
      | Just key <- stripPrefix "M4-" chord = "Super+" ++ prettyChord key
      | Just key <- stripPrefix "M1-" chord = "Alt+" ++ prettyChord key
      | Just key <- stripPrefix "C-" chord = "Ctrl+" ++ prettyChord key
      | Just key <- stripPrefix "S-" chord = "Shift+" ++ prettyChord key
      | '<':key <- chord, '>':name <- reverse key = reverse name
      | otherwise = chord

escapeMarkup :: String -> String
escapeMarkup = concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  c -> [c]

exportMenuManifest :: IO ()
exportMenuManifest = do
    let menuManifest = unlines
            [ intercalate "\t" [show page, show group, binding, icon, label]
            | (_, actions) <- myKeyGroups
            , (binding, action) <- actions
            , Just (MenuEntry page group icon label) <- [menuEntry action]
            ]
    runtime <- getEnv "XDG_RUNTIME_DIR"
    let path = runtime </> "xmonad-menu.tsv"
        temp = path ++ ".tmp"
    writeFile temp menuManifest
    renameFile temp path  -- rename so that file writing is atomic

myMouse config =
  M.fromList
    [ ((modMask config, button2), considerFloat (windows . W.sink) (sendMessage . maximizeRestore)),
      ((modMask config, button1), considerFloat translateFloatingWindow dragWindow),
      ((modMask config, button3), considerFloat resizeFloatingWindow floatTiledWindow)
    ]
  where
    translateFloatingWindow w = focus w >> mouseMoveFloatingCard w >> windows W.shiftMaster
    resizeFloatingWindow w = focus w >> mouseResizeFloatingCard w >> windows W.shiftMaster
    floatTiledWindow w = windows $ W.float w (W.RationalRect (1 / 3) (1 / 3) (1 / 3) (1 / 3))
    considerFloat whenFloat whenTiled w = do
      isFloat <- withWindowSet $ \ws -> return $ M.member w $ W.floating ws
      if isFloat then whenFloat w else whenTiled w
    considerClass cls whenOfClass whenNotOfClass w = do
      isOfClass <- hasProperty (ClassName cls) w
      if isOfClass then whenOfClass w else whenNotOfClass w

killCopy =
  let delete'' w = W.modify Nothing $ W.filter (/= w)
   in withWindowSet \ss ->
        whenJust (W.peek ss) \w ->
          when (W.member w $ delete'' w ss) $
            windows $ delete'' w

changeScreenConfig = do
  profiles <- io $ listDirectory ".config/autorandr"
  maybe_profile_name <- gridselect csillagGridSelectConfig ((\x -> (x, x)) <$> profiles)
  case maybe_profile_name of
    Just profile_name -> spawn $ "autorandr --load " ++ profile_name
    Nothing -> return ()

changeKeyboard :: X ()
changeKeyboard = do
  let basedir = ".local/share/keyboards/"
  kbds <- io $ listDirectory basedir
  maybe_kbd_name <- gridselect csillagGridSelectConfig ((\x -> (x, x)) <$> kbds)
  case maybe_kbd_name of
    Just kbd_name -> liftIO (readFile $ basedir ++ kbd_name) >>= spawn . ("kb " ++)
    Nothing -> return ()

promptWorkspaces prompt maybe_message = withWindowSet \ws -> do
    let wss = filter (/= "NSP") $ map W.tag $ filter ((/= "NSP") . W.tag) $ circshiftN (succ $ length $ W.visible ws) $ W.workspaces ws
    rofi prompt maybe_message "select or create a new workspace" wss
    where
      circshiftN :: Int -> [a] -> [a]
      circshiftN 0 lst = lst
      circshiftN k lst = circshiftN (pred k) $ circshift lst

      circshift :: [a] -> [a]
      circshift [] = []
      circshift (x : xs) = xs ++ [x]

notify :: String -> X ()
notify msg = spawn $ "dunstify -a xmonad XMonad '" ++ msg ++ "'"

spawnVolumeOSD :: X ()
spawnVolumeOSD = spawn "eww open volume --duration 1s"

spawnBrightnessOSD :: X ()
spawnBrightnessOSD = spawn "eww open brightness --duration 1s"

spawnPlayPauseOSD :: X ()
spawnPlayPauseOSD = spawn "eww open playpause --duration 1s"

spawnDoNotDisturbOSD :: X ()
spawnDoNotDisturbOSD = spawn "eww open donotdisturb --duration 1s"

getNumber :: String -> Double
getNumber = read . takeWhile isDigit

asciibar :: Double -> String
asciibar x = p ++ "% [" ++ replicate k '#' ++ replicate (n - k) ' ' ++ "]"
  where
    n = 20
    k = floor $ fromIntegral n * x / 100
    p = case show (floor x :: Int) of
      s@[_] -> ' ' : ' ' : s
      s@[_, _] -> ' ' : s
      s -> s

cmdout :: MonadIO m => String -> [String] -> m String
cmdout c argv = runProcessWithInput c argv ""

-- Skip Navigation2D's empty-workspace screen jump. If focus crosses a
-- boundary, restore both screens' focused windows, not just the active screen.
localWindowGo :: Direction2D -> X ()
localWindowGo dir = withFocused $ \_ -> withWindowSet $ \before -> do
  windowGo dir False
  after <- gets windowset
  when (W.screen (W.current after) /= W.screen (W.current before)) $
    windows (const before)

goToScreen :: ScreenId -> X ()
goToScreen i = do
  target <- screenWorkspace i
  whenJust target $ \tag -> do
    windows (W.view tag)
    warpToScreen i 0.5 0.5
    flashScreen uiAccentColor

sendToScreen :: ScreenId -> X ()
sendToScreen i = do
  screenWorkspace i >>= flip whenJust (windows . W.shift)
  goToScreen i

rofiArgs :: MonadIO m => String -> String -> [String] -> [String] -> m (Maybe String)
rofiArgs prompt placeholder args options = do
    out <- menuArgs "rofi" (["-dmenu", "-matching", "fuzzy", "-i", "-p", prompt, "-theme-str", "entry { placeholder: \"" ++ placeholder ++ "\"; }"] ++ args) options
    return $ if null out then Nothing else Just out

rofi :: MonadIO m => String -> Maybe String -> String -> [String] -> m (Maybe String)
rofi prompt maybe_message placeholder options = rofiArgs prompt placeholder (maybe [] (\msg -> ["-mesg", msg]) maybe_message) options

atopNextWorkspace :: (W.Workspace String (Layout Window) Window -> WindowSet -> WindowSet) -> X ()
atopNextWorkspace f = windows \ws -> case filter ((/= "NSP") . W.tag) $ W.hidden ws of
  w:_ -> f w ws
  [] -> ws

quickshell :: String -> X ()
quickshell name = unGrab >> spawn ("qs ipc call " ++ name)
