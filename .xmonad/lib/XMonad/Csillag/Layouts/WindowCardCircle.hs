module XMonad.Csillag.Layouts.WindowCardCircle (drawCircle) where

import Control.Monad (forM, forM_)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import XMonad
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.XUtils (stringToPixel)

type Icon = (String, [[Bool]])
type CircleKey = (Dimension, String, String, Maybe Icon)
type CircleLayers = [(Pixel, [Point])]

-- Cache both the raster and its blended colors; motion events repaint often.
newtype CircleCache = CircleCache (Map.Map CircleKey (Maybe CircleLayers))

instance ExtensionClass CircleCache where
  initialValue = CircleCache Map.empty

drawCircle :: Window -> GC -> Position -> Position -> Dimension -> String -> String -> Maybe Icon -> X ()
drawCircle w gc x y size background foreground icon = withDisplay $ \d -> do
  let key = (size, background, foreground, icon)
  CircleCache cache <- XS.get
  layers <- case Map.lookup key cache of
    Just cached -> return cached
    Nothing -> do
      cached <- catchX (Just <$> io (circleLayers d size background foreground icon)) (return Nothing)
      XS.put $ CircleCache (Map.insert key cached cache)
      return cached
  case layers of
    Just raster -> forM_ raster $ \(color, points) -> io $ do
      setForeground d gc color
      drawPoints d w gc [Point (x + px) (y + py) | Point px py <- points] coordModeOrigin
    Nothing -> do
      color <- stringToPixel d foreground
      io $ setForeground d gc color
      io $ fillArc d w gc x y size size 0 (360 * 64)
      forM_ icon $ \(name, bitmap) -> do
        ink <- stringToPixel d name
        let points = [Point (x + fromIntegral (px `div` 2)) (y + fromIntegral (py `div` 2)) | (px, py) <- centeredInk (fromIntegral size) bitmap]
        io $ setForeground d gc ink
        io $ drawPoints d w gc points coordModeOrigin

circleLayers :: Display -> Dimension -> String -> String -> Maybe Icon -> IO CircleLayers
circleLayers d size background foreground icon = do
  let colormap = defaultColormap d (defaultScreen d)
      diameter = fromIntegral size
      ink = maybe Map.empty (iconCoverage diameter . snd) icon
      dot = circleCoverage diameter
      layers = Map.fromListWith (++)
        [ ((Map.findWithDefault 0 point dot, Map.findWithDefault 0 point ink), [Point (fromIntegral x) (fromIntegral y)])
          | point@(x, y) <- Map.keys (dot `Map.union` ink)
        ]
  (bg, _) <- lookupColor d colormap background
  (fg, _) <- lookupColor d colormap foreground
  iconColor <- traverse (fmap fst . lookupColor d colormap . fst) icon
  forM (Map.toList layers) $ \((dotCoverage, inkCoverage), points) -> do
    let blend coverage src dst = (src * coverage + dst * (16 - coverage) + 8) `div` 16
        channelColor channel = fromIntegral $ blend inkCoverage (component (fromMaybe fg iconColor)) (blend dotCoverage (component fg) (component bg))
          where component = fromIntegral . channel
        color = Color 0 (channelColor color_red) (channelColor color_green) (channelColor color_blue) (doRed .|. doGreen .|. doBlue)
    pixel <- color_pixel <$> allocColor d colormap color
    return (pixel, points)

-- Sample a 4x4 grid per circle pixel. The interior keeps its original color.
circleCoverage :: Int -> Map.Map (Int, Int) Int
circleCoverage size = Map.fromList
  [ ((x, y), coverage)
    | y <- [0 .. size - 1],
      x <- [0 .. size - 1],
      let coverage = length [() | dy <- samples y, dx <- samples x, dx * dx + dy * dy <= radius * radius],
      coverage > 0
  ]
  where
    radius = 4 * size
    samples p = [8 * p + sub - radius | sub <- [1, 3, 5, 7]]

-- Center the ink bounds, ignoring blank rows and columns in the bitmap.
-- Coordinates are in half-pixels so odd/even size mismatches can be centered.
centeredInk :: Int -> [[Bool]] -> [(Int, Int)]
centeredInk size bitmap = case [(x, y) | (y, row) <- zip [0 ..] bitmap, (x, True) <- zip [0 ..] row] of
  [] -> []
  ink ->
    let offset axis = size - minimum (map axis ink) - maximum (map axis ink) - 1
        dx = offset fst
        dy = offset snd
     in [(2 * x + dx, 2 * y + dy) | (x, y) <- ink]

-- A half-pixel shift splits the ink across neighboring pixels instead of
-- rounding its position. An aligned pixel retains full coverage.
iconCoverage :: Int -> [[Bool]] -> Map.Map (Int, Int) Int
iconCoverage size bitmap = Map.fromListWith (+)
  [ ((x, y), wx * wy)
    | (px, py) <- centeredInk size bitmap,
      (x, wx) <- distribute px,
      (y, wy) <- distribute py
  ]
  where
    distribute p = case p `divMod` 2 of
      (i, 0) -> [(i, 4)]
      (i, _) -> [(i, 2), (i + 1, 2)]
