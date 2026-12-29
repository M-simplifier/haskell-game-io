module Main (main) where

import Control.Monad (forM, forM_, unless)
import Data.List qualified as List
import GameIO.Graphics.Geometry
import GameIO.Graphics.Plan

check :: String -> Bool -> IO ()
check label success = unless success (fail label)

close :: Vec3 -> Vec3 -> Bool
close a b = norm (minus a b) < 1e-5

main :: IO ()
main = do
  movingCamera
  let x = Vec3 1 0 0
      y = Vec3 0 1 0
      z = Vec3 0 0 1
      origin = Vec3 0 0 0
      translation = translateMat4 (Vec3 3 4 5)
      quarter = pi/2
  check "positions translate" (point translation x == Vec3 4 4 5)
  check "displacements do not translate" (direction translation x == x)
  check "stable diagonal" (close (unit (Vec3 1e38 0 1e38)) (unit (Vec3 1 0 1)))
  check "tiny direction" (close (unit (times 1e-30 x)) x)
  check "zero direction" (unit origin == origin)
  check "extrapolation" (between x y 2 == Vec3 (-1) 2 0)
  forM_ [(rotateXMat4,y,z),(rotateYMat4,z,x),(rotateZMat4,x,y)] $ \(turn,v,w) -> do
    check "positive quarter turn" (close (point (turn quarter) v) w)
    forM_ [-20..20::Int] $ \i -> do
      let a = fromIntegral i * 0.11
          t = translation `multiplyMat4` turn a
      check "normal frame"
        (close (cross (direction t v) (direction t w)) (direction t (cross v w)))
      check "point plus direction" (close (point t (plus v w)) (plus (point t v) (direction t w)))
  let sample u v = Vertex u v 0 u v (Color 1 0 0 1)
      simple = grid 1 1 sample
      large = grid 20000 20000 (\_ _ -> error "overflow forced a vertex")
      liftVertex v = case vertexValues v of
        (p,uv,c,n) -> VertexWithDetails (plus z p) uv c n (Vec2 3 4)
  check "empty" (combine [] == Left (InvalidMesh EmptyMesh))
  check "bad dimensions" (combine [grid 0 (-7) sample] == Left (InvalidGrid 0 (-7)))
  check "integer product" (combine [grid maxBound maxBound sample] == Left (InvalidMesh MeshTooLarge))
  check "total index count preflight" (combine [large,large] == Left (InvalidMesh MeshTooLarge))
  check "all attributes checked" (combine [simple, mapVertices (const (sample (0/0) 0)) simple]
                            == Left (InvalidMesh (InvalidVertex 4)))
  first <- either (fail . show) pure (combine [simple])
  pair <- either (fail . show) pure (combine [simple,mapVertices liftVertex (indexed first)])
  check "winding" (meshIndices first == [0,2,1,2,3,1])
  check "rebase" (meshIndices pair == meshIndices first ++ map (+4) (meshIndices first))
  check "mapped indices preserve attributes"
    (meshVertices pair == meshVertices first ++ map liftVertex (meshVertices first))
  forM_ [(m,n) | m <- [1..12], n <- [1..12]] $ \(m,n) -> do
    mesh <- either (fail . show) pure (combine [grid m n sample, simple])
    check "grid cardinality" (length (meshVertices mesh) == (m+1)*(n+1)+4 &&
                              meshIndexCount mesh == fromIntegral (6*(m*n+1)))
  putStrLn "Geometry: affine transforms, patch assembly and 144 tessellations passed."

-- Use binary fractions for translations so the inputs themselves retain
-- the same low bits after the shift. The independent reference rotates
-- one local point and solves the perspective divide in Double.
movingCamera :: IO ()
movingCamera = do
  let zero = Vec3 0 0 0
      up = Vec3 0 1 0
      ahead = Vec3 0 0 (-1)
      invalid = Vec3 (0/0) 0 0
      checked result = either (fail . show) pure result
  lens <- checked (perspectiveMat4 (pi/2) 1.5 0.5 850)
  forM_ [(invalid,ahead,up),(zero,zero,up),(zero,up,up),(zero,ahead,invalid)] $ \(eye,ray,u) ->
    check "invalid camera frame" (relativeCamera lens eye ray u == Left DegenerateCamera)
  check "non-finite lens" (relativeCamera (scaleMat4 invalid) zero ahead up == Left InvalidProjection)
  sun <- checked (orthographicMat4 30 1 0 80)
  light <- checked (relativeCamera sun (Vec3 1 2 3) ahead up)
  check "orthographic projection retains its translation"
    (projectModel light identityMat4 == multiplyMat4 sun (translateMat4 (Vec3 (-1) (-2) (-3))))
  samples <- forM [0..25 :: Int] $ \i -> do
    let t = fromIntegral i
        yaw = 0.13 + 0.000035*t
        angle = 0.07*t
        ray = Vec3 (sin yaw) 0 (-cos yaw)
        eye = Vec3 (t/64) 2 (14000+t/32)
        at = Vec3 (4+t/8) 1 (13968+t/16)
        model = multiplyMat4 (translateMat4 at)
                  (multiplyMat4 (rotateYMat4 angle) (scaleMat4 (Vec3 2 0.75 1)))
        vertex = Vec4 1 1 (-0.5) 1
        toD = realToFrac :: Float -> Double
        a = toD angle
        b = toD yaw
        x = 4 + toD t * 7/64 + 2*cos a - 0.5*sin a
        z = -32 + toD t/32 - 2*sin a - 0.5*cos a
        w = x*sin b - z*cos b
        expectedX = (x*cos b + z*sin b) / (1.5*w)
        expectedY = 0.25/w
        depth = (1-0.5/w)/(1-0.5/850)
        errors matrix =
          let Vec4 u v d q = transformVec4 matrix vertex
              pixels = max (960 * abs (toD (u/q) - expectedX)) (640 * abs (toD (v/q) - expectedY))
          in (pixels, 16777216 * abs (toD (d/q) - depth))
    camera <- checked (relativeCamera lens eye ray up)
    basis <- checked (lookAtMat4 zero ray up)
    let shift = translateMat4 (times (-1) eye)
        vp = multiplyMat4 lens (multiplyMat4 basis shift)
        result = projectModel camera model
        (pixels,steps) = errors result
    check "identity model recovers the ordinary view-projection" (projectModel camera identityMat4 == vp)
    check "cancel before rotation and projection"
      (result == multiplyMat4 lens (multiplyMat4 basis (multiplyMat4 shift model)))
    check "moving vertex agrees with analytic screen position and D32" (pixels < 0.001 && steps < 4)
    pure (errors (multiplyMat4 vp model), errors result)
  let peaks = List.foldl' (\(u,v) (x,y) -> (max u x,max v y)) (0,0)
  putStrLn ("Peak pixel / D32 error, ordinary then relative: "
    ++ show (peaks (map fst samples), peaks (map snd samples)))
