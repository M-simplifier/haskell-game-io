-- | A reusable spatial index for camera-specific draw selection.
module GameIO.Graphics.Visibility
  ( Bounds
  , bounds
  , boundsCorners
  , unionBounds
  , Frustum
  , frustum
  , Relation(..)
  , classifyBounds
  , VisibilityError(..)
  , Part(..)
  , LayerFilter(..)
  , allLayers
  , Scene
  , buildScene
  , VisibleRange
  , visibleRanges
  , rangeCount
  , rangePart
  , rangeParts
  , backToFront
  ) where

import Data.Array (Array, listArray, (!))
import Data.Bits (clearBit, testBit, (.&.), (.|.))
import qualified Data.Foldable as Foldable
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isJust)
import Data.Word (Word64)
import GameIO.Graphics.Plan (Mat4, Vec3(..), Vec4(..), mat4Columns)

-- The six values are finite and ordered. Keep double precision in the tests
-- against planes, including for boxes near the limits of a Float transform.
data Bounds = Bounds !Double !Double !Double !Double !Double !Double
  deriving (Eq, Show)

data VisibilityError
  = NonFiniteBounds
  | ReversedBounds
  | NonFiniteClipMatrix
  | ZeroClipW
  | InvalidViewMatrix
  deriving (Eq, Show)

-- | An axis-aligned enclosure. Points and zero thickness along any axis are valid.
bounds :: Vec3 -> Vec3 -> Either VisibilityError Bounds
bounds (Vec3 lx ly lz) (Vec3 hx hy hz)
  | not (all finite [lx, ly, lz, hx, hy, hz]) = Left NonFiniteBounds
  | lx > hx || ly > hy || lz > hz = Left ReversedBounds
  | otherwise = Right (Bounds (realToFrac lx) (realToFrac ly) (realToFrac lz)
                              (realToFrac hx) (realToFrac hy) (realToFrac hz))

boundsCorners :: Bounds -> (Vec3, Vec3)
boundsCorners (Bounds lx ly lz hx hy hz) =
  (Vec3 (realToFrac lx) (realToFrac ly) (realToFrac lz),
   Vec3 (realToFrac hx) (realToFrac hy) (realToFrac hz))

unionBounds :: Bounds -> Bounds -> Bounds
unionBounds (Bounds lx ly lz hx hy hz) (Bounds lx' ly' lz' hx' hy' hz') =
  Bounds (min lx lx') (min ly ly') (min lz lz') (max hx hx') (max hy hy') (max hz hz')

data Plane = Plane !Double !Double !Double !Double !Double !Double !Double !Double
data Frustum = Frustum !Plane !Plane !Plane !Plane !Plane !Plane

-- | Read a world-to-clip matrix with Vulkan's default homogeneous clip volume.
-- The six inward half-spaces are @w+x@, @w-x@, @w+y@, @w-y@, @z@ and @w-z@.
-- Constant planes are valid, including the far plane of an infinite projection.
frustum :: Mat4 -> Either VisibilityError Frustum
frustum clip = case matrixRows clip of
  Nothing -> Left NonFiniteClipMatrix
  Just (x, y, z, w)
    | Vec4 0 0 0 0 <- w -> Left ZeroClipW
    | otherwise -> Right $ Frustum
        (plane w x) (plane w $ negate4 x) (plane w y) (plane w $ negate4 y)
        (plane (Vec4 0 0 0 0) z) (plane w $ negate4 z)

-- | 'Intersecting' means it is safe to keep drawing the bounds. The tests
-- retain touching bounds and can keep boxes near a corner of the frustum.
data Relation = Outside | Intersecting | Inside deriving (Eq, Show)

classifyBounds :: Frustum -> Bounds -> Relation
classifyBounds volume box = case activePlanes volume (classifyPlane box) allPlanes of
  Nothing -> Outside
  Just 0 -> Inside
  Just _ -> Intersecting

-- | A draw or group, with an enclosure and an application-defined set of bits.
-- Payloads stay lazy. For instancing the payload can be the instance itself, an
-- index into animated data, or an entire cluster with its own resident stream.
data Part a = Part
  { partBounds :: !Bounds
  , partLayers :: !Word64
  , partPayload :: a
  } deriving (Eq, Show)

-- | Keep parts that share a bit with @includeLayers@ (when supplied) and share
-- no bit with @excludeLayers@. Zero-tagged parts pass when inclusion is absent.
data LayerFilter = LayerFilter
  { includeLayers :: !(Maybe Word64)
  , excludeLayers :: !Word64
  } deriving (Eq, Show)

allLayers :: LayerFilter
allLayers = LayerFilter Nothing 0

data Slot a = Slot !Int !(Part a)
data Span = Span !Int !Int
-- Each coordinate tracks the latest lower or earliest upper endpoint. They
-- may cross when the boxes are disjoint. Use the plane normal to choose the
-- support endpoint on each axis, then take the least favorable such endpoint
-- among the members. The sum bounds the lowest positive-support value.
data Support = Support !Double !Double !Double !Double !Double !Double
data Summary = Summary !Bounds !Support !Word64 !Word64
data Tree = Tree !Summary !Span !Children
data Children = Leaf | Branch !Tree !Tree
data Scene a = Scene !(Array Int (Slot a)) !(Maybe Tree)

-- | Build an immutable hierarchy. Query the same snapshot from any number of
-- views. Keep the index while its enclosures and layer membership remain valid.
buildScene :: [Part a] -> Scene a
buildScene [] = Scene (listArray (0, -1) []) Nothing
buildScene (part:parts) =
  let count = 1 + length parts
      (tree, ordered) = build 0 count (Slot 0 part :| zipWith Slot [1 ..] parts)
  in Scene (listArray (0, count - 1) (ordered [])) (Just $! tree)

-- | A nonempty, contiguous range of selected parts, in spatial index order.
data VisibleRange a = VisibleRange !(Array Int (Slot a)) !Span

-- | Cull whole subtrees when their enclosures miss the view, or pass through
-- whole runs when all their members qualify. Adjacent runs are coalesced.
-- Opaque batches can use the ranges directly without copying their payloads.
visibleRanges :: Frustum -> LayerFilter -> Scene a -> [VisibleRange a]
visibleRanges volume layerFilter (Scene slots root) =
  map (VisibleRange slots) (coalesce (maybe [] (\tree -> visit allPlanes filtered tree []) root))
  where
    filtered = layerFilter /= allLayers

    visit planes filterParts (Tree (Summary box support anyLayers commonLayers) span' children) rest
      | filterParts && not (matches layerFilter anyLayers commonLayers) = rest
      | otherwise = case activePlanes volume classify planes of
          Nothing -> rest
          Just remaining
            | remaining == 0 && not filterChildren -> span' : rest
            | otherwise -> case children of
                Leaf -> visitLeaf remaining filterChildren span' rest
                Branch left right -> visit remaining filterChildren left
                                      (visit remaining filterChildren right rest)
      where
        classify boundary
          | supportMinimum support boundary >= 0 = Inside
          | otherwise = classifyPlane box boundary
        filterChildren = filterParts && not (matches layerFilter commonLayers anyLayers)

    visitLeaf planes filterParts (Span start end) = go start
      where
        go index rest
          | index == end = rest
          | otherwise = case slots ! index of
              Slot _ (Part box tags _)
                | (not filterParts || matches layerFilter tags tags)
                    && isJust (activePlanes volume (classifyPlane box) planes) ->
                    Span index (index + 1) : go (index + 1) rest
                | otherwise -> go (index + 1) rest

rangeCount :: VisibleRange a -> Int
rangeCount (VisibleRange _ (Span start end)) = end - start

-- | Look up a zero-based offset in a range in O(1).
rangePart :: VisibleRange a -> Int -> Maybe (Part a)
rangePart (VisibleRange slots (Span start end)) offset
  | offset < 0 || offset >= end - start = Nothing
  | otherwise = Just (slotPart (slots ! (start + offset)))

rangeParts :: VisibleRange a -> [Part a]
rangeParts = map slotPart . rangeSlots

-- | Order translucent parts by increasing view-space Z, using the camera's
-- right-handed affine world-to-view matrix. The key is the center of the
-- enclosure. Input order to 'buildScene' breaks ties within a scene.
backToFront :: Mat4 -> [VisibleRange a] -> Either VisibilityError [Part a]
backToFront view ranges = case matrixRows view of
  Just (_, _, Vec4 x y z _, Vec4 0 0 0 1)
    | x /= 0 || y /= 0 || z /= 0 ->
        let dx = realToFrac x
            dy = realToFrac y
            dz = realToFrac z
            key (Slot ordinal (Part (Bounds lx ly lz hx hy hz) _ _)) =
              (dx * midpoint lx hx + dy * midpoint ly hy + dz * midpoint lz hz, ordinal)
        in Right (map slotPart (sortOn key (concatMap rangeSlots ranges)))
  _ -> Left InvalidViewMatrix

build :: Int -> Int -> NonEmpty (Slot a) -> (Tree, [Slot a] -> [Slot a])
build start count entries@(first :| remaining)
  | count <= leafSize = leaf
  | otherwise = case splitAt (leftCount - 1) orderedTail of
      (leftTail, rightHead:rightTail) ->
        let (left, beforeRight) = build start leftCount (orderedHead :| leftTail)
            (right, afterRight) = build (start + leftCount) (count - leftCount) (rightHead :| rightTail)
        in (Tree (joinSummary (treeSummary left) (treeSummary right)) span' (Branch left right),
            beforeRight . afterRight)
      (_, []) -> leaf
  where
    leafSize = 8
    span' = Span start (start + count)
    leaf = (Tree (Foldable.foldl' (\acc entry -> joinSummary acc (summarize entry)) (summarize first) remaining)
                 span' Leaf, (NonEmpty.toList entries ++))
    axis = longestAxis $ Foldable.foldl' (\acc entry -> unionBounds acc (centerBounds entry)) (centerBounds first) remaining
    leftCount = count `quot` 2
    orderedHead :| orderedTail = NonEmpty.sortWith (axisCenter axis . partBounds . slotPart) entries

data Axis = X | Y | Z

longestAxis :: Bounds -> Axis
longestAxis (Bounds lx ly lz hx hy hz)
  | x >= y && x >= z = X
  | y >= z = Y
  | otherwise = Z
  where
    x = hx - lx
    y = hy - ly
    z = hz - lz

axisCenter :: Axis -> Bounds -> Double
axisCenter axis (Bounds lx ly lz hx hy hz) = case axis of
  X -> midpoint lx hx
  Y -> midpoint ly hy
  Z -> midpoint lz hz

centerBounds :: Slot a -> Bounds
centerBounds (Slot _ (Part (Bounds lx ly lz hx hy hz) _ _)) = Bounds x y z x y z
  where
    x = midpoint lx hx
    y = midpoint ly hy
    z = midpoint lz hz

midpoint :: Double -> Double -> Double
midpoint lo hi = (lo + hi) * 0.5

summarize :: Slot a -> Summary
summarize (Slot _ (Part box@(Bounds lx ly lz hx hy hz) tags _)) =
  Summary box (Support lx ly lz hx hy hz) tags tags

treeSummary :: Tree -> Summary
treeSummary (Tree summary _ _) = summary

joinSummary :: Summary -> Summary -> Summary
joinSummary (Summary left supportLeft anyLeft commonLeft) (Summary right supportRight anyRight commonRight) =
  Summary (unionBounds left right) (joinSupport supportLeft supportRight)
          (anyLeft .|. anyRight) (commonLeft .&. commonRight)

joinSupport :: Support -> Support -> Support
joinSupport (Support lx ly lz hx hy hz) (Support lx' ly' lz' hx' hy' hz') =
  Support (max lx lx') (max ly ly') (max lz lz') (min hx hx') (min hy hy') (min hz hz')

-- If this is nonnegative, every member passes the conservative rejection
-- test for this plane, even when the plane crosses each member's enclosure.
supportMinimum :: Support -> Plane -> Double
supportMinimum (Support lx ly lz hx hy hz) (Plane x y z w _ _ _ _) =
  contribution x lx hx + contribution y ly hy + contribution z lz hz + w
  where
    contribution coefficient lo hi = coefficient * if coefficient < 0 then lo else hi

-- At a single part both bit sets are the same. At a node they are chosen
-- to answer whether the filter could match anyone or must match everyone.
matches :: LayerFilter -> Word64 -> Word64 -> Bool
matches (LayerFilter include exclude) forInclusion forExclusion =
  forExclusion .&. exclude == 0 && maybe True (\wanted -> wanted .&. forInclusion /= 0) include

slotPart :: Slot a -> Part a
slotPart (Slot _ part) = part

rangeSlots :: VisibleRange a -> [Slot a]
rangeSlots (VisibleRange slots (Span start end)) = map (slots !) [start .. end - 1]

coalesce :: [Span] -> [Span]
coalesce (Span start end : rest) = extend start end rest
  where
    extend lo hi (Span lo' hi' : later)
      | hi == lo' = extend lo hi' later
    extend lo hi later = Span lo hi : coalesce later
coalesce [] = []

allPlanes :: Int
allPlanes = 63

activePlanes :: Frustum -> (Plane -> Relation) -> Int -> Maybe Int
activePlanes _ _ 0 = Just 0
activePlanes (Frustum left right lower upper near far) classify mask =
  check 0 left mask >>= check 1 right >>= check 2 lower >>= check 3 upper >>= check 4 near >>= check 5 far
  where
    check bit boundary remaining
      | not (testBit remaining bit) = Just remaining
      | otherwise = case classify boundary of
          Outside -> Nothing
          Inside -> Just (clearBit remaining bit)
          Intersecting -> Just remaining
{-# INLINE activePlanes #-}

plane :: Vec4 -> Vec4 -> Plane
plane (Vec4 x y z w) (Vec4 x' y' z' w') =
  Plane (sumOf x x') (sumOf y y') (sumOf z z') (sumOf w w')
        (errorOf x x') (errorOf y y') (errorOf z z') (errorOf w w')
  where
    sumOf a b = realToFrac a + realToFrac b
    errorOf a b = (abs (realToFrac a) + abs (realToFrac b)) * (2 ** (-20))

-- The positive and negative support vertices give the extrema of the plane
-- expression over the box. The margin scales with the original clip rows,
-- where a Float dot product can lose precision even if its terms cancel.
classifyPlane :: Bounds -> Plane -> Relation
classifyPlane (Bounds lx ly lz hx hy hz) (Plane x y z w rx ry rz rw)
  | upper < negate margin = Outside
  | lower > margin = Inside
  | otherwise = Intersecting
  where
    lower = min (x * lx) (x * hx) + min (y * ly) (y * hy) + min (z * lz) (z * hz) + w
    upper = max (x * lx) (x * hx) + max (y * ly) (y * hy) + max (z * lz) (z * hz) + w
    margin = rx * max (abs lx) (abs hx) + ry * max (abs ly) (abs hy) + rz * max (abs lz) (abs hz) + rw + 1e-37

matrixRows :: Mat4 -> Maybe (Vec4, Vec4, Vec4, Vec4)
matrixRows matrix = case mat4Columns matrix of
  [Vec4 a0 a1 a2 a3, Vec4 b0 b1 b2 b3, Vec4 c0 c1 c2 c3, Vec4 d0 d1 d2 d3]
    | all finite [a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3] ->
        Just (Vec4 a0 b0 c0 d0, Vec4 a1 b1 c1 d1, Vec4 a2 b2 c2 d2, Vec4 a3 b3 c3 d3)
  _ -> Nothing

negate4 :: Vec4 -> Vec4
negate4 (Vec4 x y z w) = Vec4 (-x) (-y) (-z) (-w)

finite :: Float -> Bool
finite value = not (isNaN value || isInfinite value)
