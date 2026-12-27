{-# LANGUAGE ForeignFunctionInterface #-}

-- Rounded outer edges for WindowCard's rail/client pairs.
module XMonad.Csillag.Layouts.WindowCardShape
  ( CardShape (..),
    ShapeState,
    emptyShapeState,
    syncCardShapes,
    handleShapeTimer,
    clearCardShapes,
    roundedRectRows,
  )
where

import Control.Monad (forM, forM_, unless, when)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import Foreign.C.Types (CInt (..), CShort, CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import XMonad
import XMonad.Util.Timer (TimerId, handleTimer, startTimer)

-- Keep the rail XID with the cached geometry: it also identifies the owner
-- of the client's mask when windows move between layouts or screens.
data CardShape = CardShape Window (Dimension, Dimension)
  deriving (Eq, Read, Show)

data ShapeState = ShapeState
  { appliedShapes :: Map.Map Window CardShape,
    pendingShapeCheck :: Maybe (TimerId, Set.Set Window)
  }
  deriving (Read, Show)

emptyShapeState :: ShapeState
emptyShapeState = ShapeState Map.empty Nothing

syncCardShapes :: Int -> Dimension -> [(Window, CardShape)] -> ShapeState -> X ShapeState
syncCardShapes radius railWidth targets (ShapeState old pendingCheck) = do
  border <- asks (borderWidth . config)
  if radius <= 0 || border /= 0
    then return emptyShapeState
    else withShapeMarker $ \d marker -> do
      updates <- forM targets $ \(client, target@(CardShape rail (width, height))) -> do
        let previous = Map.lookup client old
        applied <- if previous == Just target
          then return True
          else io $ markCardShape d marker radius rail client railWidth width height previous
        unless applied $ when (previous /= Nothing) $ io $ clearCardShape d marker rail client
        return $ if applied then Just (client, target) else Nothing
      let active = Map.fromList (catMaybes updates)
          changed = Map.keysSet $ Map.filterWithKey (\w target -> Map.lookup w old /= Just target) active
          queued = changed `Set.union` (Map.keysSet active `Set.intersection` maybe Set.empty snd pendingCheck)
      -- XMonad configures clients after redoLayout returns. Check once after
      -- they have had time to process the resize, batching checks in one timer.
      nextCheck <- if Set.null queued
        then return Nothing
        else do
          timer <- maybe (startTimer (1 / 10)) (return . fst) pendingCheck
          return $ Just (timer, queued)
      return $ ShapeState active nextCheck

handleShapeTimer :: Int -> Dimension -> ShapeState -> Event -> X (Maybe ShapeState)
handleShapeTimer radius railWidth shapeState event = case pendingShapeCheck shapeState of
  Nothing -> return Nothing
  Just (timer, queued) -> handleTimer timer event $ do
    withShapeMarker $ \d marker ->
      forM_ (Map.toList $ Map.restrictKeys (appliedShapes shapeState) queued) $ \(client, CardShape rail (width, height)) ->
        withWindowAttributes d client $ \wa -> do
          let sizeMatches = (wa_width wa, wa_height wa) == (fromIntegral width, fromIntegral height)
          when (sizeMatches && wa_map_state wa == waIsViewable && wa_border_width wa == 0) $
            io $ restoreMissingClientShape d marker radius rail client railWidth width height
    return $ Just shapeState {pendingShapeCheck = Nothing}

clearCardShapes :: ShapeState -> [Window] -> X ()
clearCardShapes shapeState clients = do
  let shapes = Map.restrictKeys (appliedShapes shapeState) (Set.fromList clients)
  unless (Map.null shapes) $ withShapeMarker $ \d marker ->
    forM_ (Map.toList shapes) $ \(client, CardShape rail _) -> io $ clearCardShape d marker rail client

withShapeMarker :: (Display -> Atom -> X a) -> X a
withShapeMarker action = withDisplay $ \d -> getAtom "_XMONAD_WINDOWCARD" >>= action d

-- Minimal X Shape bindings; the X11 package already links libXext.
foreign import ccall unsafe "XShapeQueryExtents"
  queryShape :: Display -> Window -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CUInt -> Ptr CUInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CUInt -> Ptr CUInt -> IO CInt

foreign import ccall unsafe "XShapeCombineRectangles"
  combineRectangles :: Display -> Window -> CInt -> CInt -> CInt -> Ptr Rectangle -> CInt -> CInt -> CInt -> IO ()

foreign import ccall unsafe "XShapeCombineMask"
  combineMask :: Display -> Window -> CInt -> CInt -> CInt -> Pixmap -> CInt -> IO ()

shapeBounding, shapeSet, unsorted :: CInt
shapeBounding = 0
shapeSet = 0
unsorted = 0

-- The marker tells Picom not to re-round either half. Its value is the rail XID
-- so that cleanup on one screen cannot undo a card already placed on another.
markCardShape :: Display -> Atom -> Int -> Window -> Window -> Dimension -> Dimension -> Dimension -> Maybe CardShape -> IO Bool
markCardShape d marker requested rail client railWidth clientWidth height previous =
  case cardRadius requested railWidth clientWidth height of
    Nothing -> pure False
    Just radius -> do
      owner <- getWindowProperty32 d marker client
      canShape <- case owner of
        Just [_] -> pure True
        _ -> hasDefaultShape d client
      when canShape $ do
        let unchangedRail = case previous of
              Just (CardShape oldRail (oldWidth, oldHeight)) ->
                owner == Just [fromIntegral rail] && oldRail == rail && oldHeight == height
                  && cardRadius requested railWidth oldWidth oldHeight == Just radius
              Nothing -> False
        unless unchangedRail $ setCardShape d rail True radius railWidth height
        setCardShape d client False radius clientWidth height
        when (owner /= Just [fromIntegral rail]) $ do
          changeProperty32 d rail marker cARDINAL propModeReplace [fromIntegral rail]
          changeProperty32 d client marker cARDINAL propModeReplace [fromIntegral rail]
      pure canShape

-- A deferred check after resize: repair only a mask that disappeared, never
-- replace a new client-provided shape or touch a window we no longer decorate.
restoreMissingClientShape :: Display -> Atom -> Int -> Window -> Window -> Dimension -> Dimension -> Dimension -> IO ()
restoreMissingClientShape d marker requested rail client railWidth clientWidth height =
  forM_ (cardRadius requested railWidth clientWidth height) $ \radius -> do
    owner <- getWindowProperty32 d marker client
    when (owner == Just [fromIntegral rail]) $ do
      missing <- hasDefaultShape d client
      when missing $ setCardShape d client False radius clientWidth height

cardRadius :: Int -> Dimension -> Dimension -> Dimension -> Maybe Int
cardRadius requested railWidth clientWidth height
  | requested <= 0 || any (== 0) dims || any (> limit) dims = Nothing
  | otherwise = Just $ minimum [requested, fromIntegral railWidth - 1, fromIntegral clientWidth - 1, fromIntegral height `div` 2]
  where
    dims = [railWidth, clientWidth, height]
    limit = fromIntegral (maxBound :: CShort)

setCardShape :: Display -> Window -> Bool -> Int -> Dimension -> Dimension -> IO ()
setCardShape d w roundLeft radius width height =
  withArrayLen (cornerRows roundLeft radius (fromIntegral width) (fromIntegral height)) $ \n rects ->
    combineRectangles d w shapeBounding 0 0 rects (fromIntegral n) shapeSet unsorted

clearCardShape :: Display -> Atom -> Window -> Window -> IO ()
clearCardShape d marker rail client = do
  combineMask d rail shapeBounding 0 0 0 shapeSet
  deleteProperty d rail marker
  owner <- getWindowProperty32 d marker client
  when (owner == Just [fromIntegral rail]) $ do
    combineMask d client shapeBounding 0 0 0 shapeSet
    deleteProperty d client marker

-- Skip clients with a custom bounding or clip shape. A failed query (e.g. no
-- SHAPE extension) also leaves the pair untouched.
hasDefaultShape :: Display -> Window -> IO Bool
hasDefaultShape d w =
  alloca $ \bs -> alloca $ \bx -> alloca $ \by -> alloca $ \bw -> alloca $ \bh ->
    alloca $ \cs -> alloca $ \cx -> alloca $ \cy -> alloca $ \cw -> alloca $ \ch -> do
      ok <- queryShape d w bs bx by bw bh cs cx cy cw ch
      if ok == 0
        then pure False
        else do
          bounding <- peek bs
          clip <- peek cs
          pure (bounding == 0 && clip == 0)

-- Mirror the left inset on the right for a standalone rounded rectangle.
roundedRectRows :: Int -> Dimension -> Dimension -> [Rectangle]
roundedRectRows radius w h =
  [Rectangle x y (width - fromIntegral x) height
  | Rectangle x y width height <- cornerRows True r (fromIntegral w) (fromIntegral h)]
  where r = min radius (fromIntegral (min w h `div` 2))

-- Pixel-center sampling of a quarter circle. Only the outer edge is inset;
-- every row reaches the seam. X Shape masks have hard (not antialiased) edges.
cornerRows :: Bool -> Int -> Int -> Int -> [Rectangle]
cornerRows roundLeft r w h =
  [rect y 1 (inset y) | y <- [0 .. r - 1]]
    ++ [rect r (h - 2 * r) 0 | h > 2 * r]
    ++ [rect (h - 1 - y) 1 (inset y) | y <- [r - 1, r - 2 .. 0]]
  where
    rect :: Int -> Int -> Int -> Rectangle
    rect y height i = Rectangle (fromIntegral $ if roundLeft then i else 0) (fromIntegral y) (fromIntegral $ w - i) (fromIntegral height)
    inset y = length $ takeWhile (outside y) [0 .. r - 1]
    outside y x = square (2 * r - 2 * x - 1) + square (2 * r - 2 * y - 1) > square (2 * r)
    square n = n * n
