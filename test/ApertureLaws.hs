module Main (main) where

import Control.Monad (forM_, unless)
import GameIO.Graphics.Aperture
import GameIO.Graphics.Plan
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface (F, v3, v4, w, x, y)

main :: IO ()
main = do
  intersectionChecks
  projectionChecks
  compositeChecks
  putStrLn "Aperture ray, projection, and composition checks passed."

intersectionChecks :: IO ()
intersectionChecks = do
  -- Construct a plane through the point at the known parameter on each ray.
  -- Normal reversals and rescalings describe the same geometric plane.
  forM_ [(dx, dy, t, weight) | dx <- [-2.5, 0, 1], dy <- [-1, 0.75],
                              t <- [-4, 0.002, 1, 100], weight <- [-1e10, -1, 1e-10, 1]] $
    \(dx, dy, t, weight) -> do
      let Vec3 ox oy oz = Vec3 1 (-2) 6
          normalX = 2
          normalY = -0.5
          normalZ = 9
          offset = -(normalX * (ox + t * dx) + normalY * (oy + t * dy) + normalZ * (oz - t))
      scalarNear ("known ray parameter " ++ show (dx, dy, t, weight)) t
        (portalIntersection (v3 (lit ox) (lit oy) (lit oz)) (v3 (lit dx) (lit dy) (-1))
          (v4 (lit (weight * normalX)) (lit (weight * normalY)) (lit (weight * normalZ))
              (lit (weight * offset))))
  scalarExact "parallel ray" (-1) (portalIntersection (v3 0 0 3) (v3 1 0 0) (v4 0 0 2 0))
  scalarExact "coplanar ray" (-1) (portalIntersection (v3 1 0 0) (v3 1 0 0) (v4 0 0 2 0))
  scalarExact "zero normal" (-1) (portalIntersection (v3 0 0 3) (v3 0 0 1) (v4 0 0 0 1))
  scalarExact "eye on plane" 0 (portalIntersection (v3 2 9 0) (v3 0 0 1) (v4 0 0 2 0))
  scalarExact "grazing ray with representable hit" 4
    (portalIntersection (v3 (-4e-12) 0 2) (v3 1e-12 0 (-1)) (v4 1 0 0 0))
  scalarExact "hit overflows Float" (-1)
    (portalIntersection (v3 0 0 0) (v3 1e-12 0 (-1)) (v4 1 0 0 (-1e38)))
  scalarExact "overflowed denominator" (-1)
    (portalIntersection (v3 0 0 0) (v3 1e38 0 (-1)) (v4 1e38 0 0 (-1)))
  scalarExact "unordered plane input" (-1)
    (portalIntersection (v3 0 0 3) (v3 0 0 (-1)) (v4 0 0 (lit (0/0)) 0))

projectionChecks :: IO ()
projectionChecks = do
  forM_ [(near, far) | near <- [0.001, 0.25, 4], far <- [8, 100, 2048]] $ \(near, far) -> do
    projection <- either (fail . show) pure (perspectiveMat4 1.1 1.6 near far)
    let distances = near : [near + (far - near) * i / 64 | i <- [1..63]]
    depths <- mapM (\d -> evalScalar (perspectiveDepth (lit near) (lit far) (lit d))) distances
    forM_ (zip distances depths) $ \(d, z) -> do
      let Vec4 _ _ clipZ clipW = transformVec4 projection (Vec4 (d/7) (-d/8) (-d) 1)
      check ("projection matrix agreement at " ++ show (near, far, d)) (abs (z - clipZ/clipW) <= 2e-6)
    forM_ [0..256 :: Int] $ \i -> do
      let sample = fromIntegral i / 256 :: Double
          distance = recip ((1-sample)/realToFrac near + sample/realToFrac far)
          z = lit (realToFrac sample)
      scalarNear "recovered eye depth" (realToFrac distance) (linearDepth (lit near) (lit far) z)
      scalarNear "recovered inverse" (realToFrac (recip distance)) (reciprocalDepth (lit near) (lit far) z)
    check "device depth is monotone" (and (zipWith (<=) depths (drop 1 depths)))
    check "in-frustum depths stay below the far sentinel" (all (\z -> 0 <= z && z < 1) depths)
  scalarExact "forward opening before the near plane" 0 (perspectiveDepth 0.25 30 1e-20)
  scalarExact "last valid plane despite rounding to far" (encodeFloat 16777215 (-24))
    (perspectiveDepth 0.25 1e9 5e8)
  scalarExact "cleared depth survives long range" 1e12 (linearDepth 0.001 1e12 1)
  scalarExact "near saturation" 0.1 (linearDepth 0.1 1e5 (-1))
  scalarExact "beyond far" 1e3 (linearDepth 0.1 1e3 2)
  scalarExact "bad projection" 0 (linearDepth 0 1 0.5)
  scalarExact "bad inverse" 0 (reciprocalDepth 1 1 0.5)
  scalarExact "invalid sample" 0 (reciprocalDepth 0.1 1 (lit (0/0)))
  scalarExact "exact far plane" 1 (perspectiveDepth 0.25 30 30)
  scalarExact "past the far plane" 1 (perspectiveDepth 0.25 30 31)
  scalarExact "behind the eye" 1 (perspectiveDepth 0.25 30 (-3))
  scalarExact "at the eye" 1 (perspectiveDepth 0.25 30 0)
  scalarExact "zero near distance" 1 (perspectiveDepth 0 30 1)
  scalarExact "reversed clip distances" 1 (perspectiveDepth 30 0.25 1)
  scalarExact "zero range" 1 (perspectiveDepth 1 1 1)
  scalarExact "nonfinite far distance" 1 (perspectiveDepth 0.25 (lit (1/0)) 2)
  scalarExact "unordered hit" 1 (perspectiveDepth 0.25 30 (lit (0/0)))
  -- Only one representable view depth lies strictly between these clip planes.
  let ulp = encodeFloat 1 (-23)
  scalarNear "two ULP clip range" 0.5 (perspectiveDepth 1 (lit (1 + 2 * ulp)) (lit (1 + ulp)))

compositeChecks :: IO ()
compositeChecks = do
  let currentColor = Color 0.75 0.25 0.5 1
      otherColor = Color 0.125 0.5 0.875 0.25
      transformed = Color 0.5 0.125 0.75 0.25
      cases =
        [ ("current occluder",   0.5,  1, 0.25, 0.75, (currentColor, 0.25))
        , ("other near leak",    0.5,  1, 0.75, 0.25, (currentColor, 0.75))
        , ("both behind",       0.5,  1, 1,    0.75, (transformed, 0.75))
        , ("depth tie",         0.5,  1, 0.5,  0.5,  (transformed, 0.5))
        , ("other sky",         0.5,  1, 0.75, 1,    (transformed, 1))
        , ("current sky",       0.5, -1, 1,    0.75, (currentColor, 1))
        , ("rim",               0.5,  0, 0.75, 0.75, (currentColor, 0.75))
        , ("behind eye",       -0.1,  1, 0.75, 0.75, (currentColor, 0.75))
        , ("near clipped",      0,    1, 0.75, 0.75, (transformed, 0.75))
        , ("far clipped",       1,    1, 1,    1,    (currentColor, 1))
        , ("outside viewport",  1.1,  1, 1,    1,    (currentColor, 1))
        , ("unordered plane",   0/0,  1, 0.75, 0.75, (currentColor, 0.75))
        , ("unordered mask",    0.5,  0/0, 1, 1,    (currentColor, 1))
        ]
      depthColor d = Color d 0 0 1
  forM_ cases $ \(label, plane, inside, a, b, expected) -> do
    let sample slot uv | uv == Vec2 0.25 0.75 = case slot of
          Texture0 -> currentColor
          Texture1 -> depthColor a
          Texture2 -> otherColor
          Texture3 -> depthColor b
        sample _ _ = Color 0 0 0 0
        tint color = v4 (y color) (x color) 0.75 (w color)
        shader = depthComposite (lit plane) (lit inside) tint
    check label (evaluateFragmentWithDepth shader sample parameter quad == Just expected)

lit :: Float -> F l Float
lit = FloatLiteral

parameter :: UniformSlot -> Vec4
parameter _ = Vec4 0 0 0 0

quad :: FragmentQuad
quad = FragmentQuad sample sample sample sample
  where
    point = Vec3 0 0 0
    sample = FragmentSample (Vec2 0.25 0.75) (Color 1 1 1 1) point point point point
      (Vec2 0 0) (Vec4 0 0 0.2 1) True

evalScalar :: (forall l. F l Float) -> IO Float
evalScalar expression = case evaluateFragment (FragmentShader (v4 expression 0 0 1)) unused parameter quad of
  Just (Color value _ _ _) -> pure value
  Nothing -> fail "Scalar aperture fixture was discarded"
  where
    unused _ _ = Color 0 0 0 0

scalarExact, scalarNear :: String -> Float -> (forall l. F l Float) -> IO ()
scalarExact label expected expression = do
  actual <- evalScalar expression
  check (label ++ ", expected " ++ show expected ++ ", observed " ++ show actual) (actual == expected)
scalarNear label expected expression = do
  actual <- evalScalar expression
  check (label ++ ", expected " ++ show expected ++ ", observed " ++ show actual)
    (abs (actual - expected) <= 2e-6 * max 1 (abs expected))

check :: String -> Bool -> IO ()
check description passed = unless passed (fail description)
