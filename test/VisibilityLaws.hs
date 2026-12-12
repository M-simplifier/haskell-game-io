module Main (main) where

import Control.Monad (forM_, unless)
import Data.Bits (bit, (.&.), (.|.))
import qualified Data.Foldable as Foldable
import Data.List (sort, sortOn, transpose)
import Data.Word (Word64)
import GameIO.Graphics.Plan
import GameIO.Graphics.Visibility

main :: IO ()
main = do
  clipCases
  rangeCases
  compareWithCorners
  transparency
  putStrLn "Visibility laws passed (clip boundaries, corner reference, layer filtering, ranges, view ordering)"

clipCases :: IO ()
clipCases = do
  assert "inverted bound is rejected" $ bounds (Vec3 0 2 0) (Vec3 1 1 1) == Left ReversedBounds
  assert "infinite bound is rejected" $ bounds (Vec3 0 0 0) (Vec3 1 1 (1 / 0)) == Left NonFiniteBounds
  assert "NaN bound is rejected" $ bounds (Vec3 (0 / 0) 0 0) (Vec3 1 1 1) == Left NonFiniteBounds
  case frustum (scaleMat4 (Vec3 1 1 (0 / 0))) of
    Left NonFiniteClipMatrix -> pure ()
    _ -> fail "NaN in clip matrix"
  case frustum (mat4FromColumns (Vec4 1 0 0 0) (Vec4 0 1 0 0) (Vec4 0 0 1 0) (Vec4 0 0 0 0)) of
    Left ZeroClipW -> pure ()
    _ -> fail "a matrix with identically zero clip W should be rejected"

  volume <- success (frustum identityMat4)
  forM_ [ Vec3 (-1) 0 0.5, Vec3 1 0 0.5, Vec3 0 (-1) 0.5, Vec3 0 1 0.5
        , Vec3 0 0 0, Vec3 0 0 1 ] $ \corner -> do
    point <- success (bounds corner corner)
    assert "all six clip faces include contact" (classifyBounds volume point == Intersecting)
  forM_ [ Vec3 (-1.01) 0 0.5, Vec3 1.01 0 0.5, Vec3 0 (-1.01) 0.5, Vec3 0 1.01 0.5
        , Vec3 0 0 (-0.01), Vec3 0 0 1.01 ] $ \corner -> do
    point <- success (bounds corner corner)
    assert "outside each clip face" (classifyBounds volume point == Outside)
  -- All eight corners are outside. The beam still crosses the viewport.
  beam <- success (bounds (Vec3 (-5000) (-0.1) 0.4) (Vec3 5000 0.1 0.6))
  assert "large beam crosses the frustum" (classifyBounds volume beam == Intersecting)
  smallBox <- success (bounds (Vec3 (-0.5) (-0.25) 0.1) (Vec3 0.5 0.25 0.9))
  assert "small box is inside" (classifyBounds volume smallBox == Inside)
  assert "joining enclosed boxes keeps the enclosure" (unionBounds beam (unionBounds beam beam) == beam)
  assert "bounds corners round-trip" $ uncurry bounds (boundsCorners smallBox) == Right smallBox

  projection <- success (perspectiveMat4 (pi / 2) 1 1 10)
  perspective <- success (frustum projection)
  behindEye <- success $ bounds (Vec3 (-0.1) (-0.1) 1) (Vec3 0.1 0.1 2)
  crossesEye <- success $ bounds (Vec3 (-0.1) (-0.1) (-2)) (Vec3 0.1 0.1 2)
  assert "positive NDC from negative W cannot admit a point" (classifyBounds perspective behindEye == Outside)
  assert "box spanning the camera and near plane stays visible" (classifyBounds perspective crossesEye == Intersecting)

  let infiniteProjection = mat4FromColumns (Vec4 1 0 0 0) (Vec4 0 (-1) 0 0)
                           (Vec4 0 0 (-1) (-1)) (Vec4 0 0 (-1) 0)
      reversedDepth = mat4FromColumns (Vec4 1 0 0 0) (Vec4 0 1 0 0)
                        (Vec4 0 0 (-1) 0) (Vec4 0 0 1 1)
  infinite <- success (frustum infiniteProjection)
  reversed <- success (frustum reversedDepth)
  distant <- success $ bounds (Vec3 0 0 (-10000)) (Vec3 0.5 0.5 (-9999))
  assert "constant far half-space of infinite projection" (classifyBounds infinite distant == Inside)
  assert "reversed depth keeps the same clip interval" (classifyBounds reversed smallBox == Inside)

  let shiftedClip = translateMat4 (Vec3 (-1000000) 0 0)
  shifted <- success (frustum shiftedClip)
  translatedEdge <- success $ bounds (Vec3 1000001 0 0.5) (Vec3 1000001 0 0.5)
  assert "cancellation at a distant clip face retains contact" (classifyBounds shifted translatedEdge == Intersecting)

rangeCases :: IO ()
rangeCases = do
  volume <- success (frustum identityMat4)
  assert "an empty scene produces no ranges" (null (visibleRanges volume allLayers (buildScene [] :: Scene Int)))
  box <- success $ bounds (Vec3 0 0 0.5) (Vec3 0 0 0.5)
  let parts = [Part box (if even key then 1 else 2) key | key <- [0 .. 63 :: Int]]
      scene = buildScene parts
      allVisible = visibleRanges volume allLayers scene
      omit = visibleRanges volume (LayerFilter Nothing 1) scene
      includeAndExclude = visibleRanges volume (LayerFilter (Just 1) 1) scene
      readParts = map partPayload . concatMap rangeParts
  assert "fully included subtree is a single addressable span" (map rangeCount allVisible == [64])
  assert "mask with alternating hidden entries splits the ranges" (map rangeCount omit == replicate 32 1)
  assert "only the tagged parts are omitted" (sort (readParts omit) == [1, 3 .. 63])
  assert "an excluded tag takes precedence over inclusion" (null includeAndExclude)
  assert "an empty inclusion matches nothing" (null (visibleRanges volume (LayerFilter (Just 0) 0) scene))
  forM_ (allVisible ++ omit) $ \range -> do
    assert "indexed and sequential selection agree" $
      map (rangePart range) [0 .. rangeCount range - 1] == map Just (rangeParts range)
    assert "offset out of range is absent" $
      rangePart range (-1) == Nothing && rangePart range (rangeCount range) == Nothing

  let duplicates = [Part box 0 (7 :: Int), Part box 0 7]
  assert "zero-tagged parts retain multiplicity with no include filter" $
    readParts (visibleRanges volume (LayerFilter Nothing 7) (buildScene duplicates)) == [7, 7]
  assert "zero-tagged parts need an unrestricted inclusion" $
    null (visibleRanges volume (LayerFilter (Just 7) 0) (buildScene duplicates))

  crossing <- mapM (\key -> do
    let x = fromIntegral key / 40
    intersects <- success (bounds (Vec3 x 0 (-0.25)) (Vec3 x 0 0.25))
    pure (Part intersects 0 key)) [0 .. 31 :: Int]
  rejected <- success (bounds (Vec3 0.5 0 (-0.35)) (Vec3 0.5 0 (-0.15)))
  assert "parts on opposite sides of the near plane keep their own result" $
    sort (readParts (visibleRanges volume allLayers (buildScene (Part rejected 0 32 : crossing)))) == [0 .. 31]
  assert "every retained part can cross a clip plane" $
    map rangeCount (visibleRanges volume allLayers (buildScene crossing)) == [32]

compareWithCorners :: IO ()
compareWithCorners = do
  projection <- success (perspectiveMat4 1.25 1.3 0.3 24)
  parallel <- success (orthographicMat4 10 1.4 0.2 30)
  cameras <- mapM (\eye -> success (lookAtMat4 eye (Vec3 0 0 (-4)) (Vec3 0 1 0)))
    [Vec3 0 0 0, Vec3 2 (-4) (-3), Vec3 7 3 1, Vec3 (-2) 2 (-3), Vec3 (-9) 0 (-5)]
  let matrices = identityMat4 : [multiplyMat4 p camera | p <- [projection, parallel], camera <- cameras]
      filters = [allLayers, LayerFilter (Just 2) 4, LayerFilter Nothing 2, LayerFilter (Just 5) 0]
      position seed jump magnitude = fromIntegral (((seed * jump) `rem` 257) - 128) / magnitude
  parts <- mapM (\key -> do
    let x = position key 113 8
        y = position key 137 9
        z = position key 149 7
        dx = 0.12 + fromIntegral (key `mod` 13) / 7
        dy = 0.21 + fromIntegral (key `mod` 9) / 11
        dz = 0.33 + fromIntegral (key `mod` 7) / 7
        layerBits = bit (key `mod` 4) .|. (if key `mod` 3 == 0 then 4 else 0)
    box <- success $ bounds (Vec3 x y z) (Vec3 (x + dx) (y + dy) (z + dz))
    pure (Part box layerBits key)) [1 .. 193 :: Int]
  let scene = buildScene parts
  forM_ (zip [0 :: Int ..] matrices) $ \(viewIndex, matrix) -> do
    volume <- success (frustum matrix)
    forM_ parts $ \part -> do
      let box = partBounds part
          reference = cornerReference matrix box
          measured = classifyBounds volume box
          label = show (viewIndex, partPayload part, reference, measured)
      assert ("plane-support test agrees with independently projected corners " ++ label) (reference == measured)
    forM_ filters $ \filter' -> do
      let runs = visibleRanges volume filter' scene
          visible = sort (map partPayload (concatMap rangeParts runs))
          expected = [partPayload part | part <- parts, cornerReference matrix (partBounds part) /= Outside,
                        referenceLayers filter' (partLayers part)]
      assert ("same reusable index agrees with the linear reference " ++ show (viewIndex, filter'))
        (visible == expected)

-- Project all eight corners with exact arithmetic on the stored Float matrix.
-- Classify direct homogeneous clipping inequalities without extracting planes.
cornerReference :: Mat4 -> Bounds -> Relation
cornerReference matrix box
  | any (all (< 0)) distances = Outside
  | all (all (> 0)) distances = Inside
  | otherwise = Intersecting
  where
    (Vec3 lx ly lz, Vec3 hx hy hz) = boundsCorners box
    coordinates = [[toRational x, toRational y, toRational z, 1] |
                    x <- [lx, hx], y <- [ly, hy], z <- [lz, hz]]
    scale v (Vec4 x y z w) = (v * toRational x, v * toRational y, v * toRational z, v * toRational w)
    add (x, y, z, w) (x', y', z', w') = (x + x', y + y', z + z', w + w')
    project point = Foldable.foldl' add (0, 0, 0, 0) (zipWith scale point (mat4Columns matrix))
    clipDistances (x, y, z, w) = [w + x, w - x, w + y, w - y, z, w - z]
    distances = transpose [clipDistances (project point) | point <- coordinates]

referenceLayers :: LayerFilter -> Word64 -> Bool
referenceLayers (LayerFilter include exclude) tags =
  accepts include && tags .&. exclude == 0
  where
    accepts Nothing = True
    accepts (Just mask) = any (\index -> tags .&. bit index /= 0 && mask .&. bit index /= 0) [0 .. 63]

transparency :: IO ()
transparency = do
  let makePart (key, x, z) = do
        box <- success (bounds (Vec3 x 0 z) (Vec3 x 0 z))
        pure (Part box 0 key)
      positions = zip3 [0 .. 31 :: Int] [0.85 - fromIntegral i / 20 | i <- [0 .. 31 :: Int]] (cycle [0.2, 0.8, 0.4, 0.4])
  parts <- mapM makePart positions
  clip <- success (frustum identityMat4)
  let runs = visibleRanges clip allLayers (buildScene parts)
      intoZ = scaleMat4 (Vec3 1 1 (-1))
      expected = [key | (key, _, _) <- sortOn (\(_, _, z) -> negate z) positions]
  ordered <- success (backToFront intoZ runs)
  assert "back-to-front matches signed view depth with stable equal-depth input order" $
    map partPayload ordered == expected
  fartherLeft <- success (lookAtMat4 (Vec3 0 0 0) (Vec3 1 0 0) (Vec3 0 1 0))
  alongX <- success (backToFront fartherLeft runs)
  assert "camera rotation changes the depth key" $
    map partPayload alongX == [key | (key, _, _) <- sortOn (\(_, x, _) -> negate x) positions]
  perspective <- success (perspectiveMat4 1 1 0.3 24)
  assert "a projection cannot substitute for the world-to-view matrix" $
    backToFront perspective runs == Left InvalidViewMatrix
  assert "a degenerate view cannot define a depth key" $
    backToFront (scaleMat4 (Vec3 1 1 0)) runs == Left InvalidViewMatrix

success :: Show error => Either error a -> IO a
success = either (fail . show) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
