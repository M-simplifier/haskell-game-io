{-# LANGUAGE DataKinds #-}

module Main (main) where

import Control.Monad (forM_, unless)
import GameIO.Graphics.Plan
import GameIO.Graphics.Shader qualified as Shader
import GameIO.Motion

main :: IO ()
main = do
  rotationChecks
  hierarchyChecks
  worldPlacementChecks
  skinChecks
  rejectionChecks
  finiteVertexChecks
  putStrLn "Motion rotation, hierarchy, world placement, and skinning laws passed."

rotationChecks :: IO ()
rotationChecks = do
  let quarterTurn = pi / 2
      transform = Transform (Vec3 10 0 4) (rotationZ quarterTurn) (Vec3 2 3 1)
  checkV4 "transform scales, rotates, then translates" (Vec4 13 4 5 1)
    (transformVec4 (transformMatrix transform) (Vec4 2 (-1) 1 1))
  checkV4 "composition applies the second rotation first" (Vec4 0 1 0 0)
    (transformVec4 (rotationMatrix (composeRotation (rotationX quarterTurn) (rotationY quarterTurn))) (Vec4 1 0 0 0))
  forM_ [-30 .. 30 :: Int] $ \n -> do
    let angle = fromIntegral n * pi / 10
    checkMat "rotation Y agrees with the graphics convention" (rotateYMat4 angle) (rotationMatrix (rotationY angle))
  let a = rotationZ (pi * 17 / 18)
      b = rotationZ (-pi * 17 / 18)
  forM_ [1 .. 7 :: Int] $ \n -> do
    let t = fromIntegral n / 8
        angle = pi * (17 + 2 * t) / 18
    checkV4 "the short arc crosses pi at constant angular speed" (Vec4 (cos angle) (sin angle) 0 0)
      (transformVec4 (rotationMatrix (interpolateRotation t a b)) (Vec4 1 0 0 0))
  let Vec4 x y z w = rotationQuaternion b
  opposite <- success (quaternionRotation (Vec4 (-x) (-y) (-z) (-w)))
  checkMat "quaternion sign represents the same interpolated orientation"
    (rotationMatrix (interpolateRotation 0.3 a b)) (rotationMatrix (interpolateRotation 0.3 a opposite))
  smallAxis <- success (axisAngle (Vec3 0 0 1e-40) quarterTurn)
  checkMat "a subnormal nonzero axis can be normalized" (rotationMatrix (rotationZ quarterTurn)) (rotationMatrix smallAxis)
  bigQuaternion <- success (quaternionRotation (Vec4 0 0 3e38 3e38))
  checkMat "large quaternion input is normalized without overflow"
    (rotationMatrix (rotationZ quarterTurn)) (rotationMatrix bigQuaternion)

hierarchyChecks :: IO ()
hierarchyChecks = do
  let base = Transform (Vec3 3 1 (-2)) (rotationY 0.7) (Vec3 2 3 4)
      elbow = Transform (Vec3 0 2 0) (rotationY 0.9) (Vec3 1 0.5 (-2))
      tip = Transform (Vec3 1 0 0) (rotationY (-0.3)) unitScale
      reference (translation, angle, scaling) =
        translateMat4 translation `multiplyMat4` rotateYMat4 angle `multiplyMat4` scaleMat4 scaling
  rig <- success (makeRig [JointSpec Nothing base, JointSpec (Just (Joint 0)) elbow, JointSpec (Just (Joint 1)) tip])
  matrix <- modelJoint (bindPose rig) 2
  checkMat "hierarchical composition retains shear from rotated nonuniform scales"
    (reference (Vec3 3 1 (-2), 0.7, Vec3 2 3 4) `multiplyMat4`
     reference (Vec3 0 2 0, 0.9, Vec3 1 0.5 (-2)) `multiplyMat4`
     reference (Vec3 1 0 0, -0.3, unitScale)) matrix
  palette <- success (skinPalette (bindPose rig))
  forM_ [0 .. 2] $ \n -> do
    bindSkin <- required "bind palette joint" (jointSkinMatrix palette (Joint n))
    checkMat "bind times inverse bind is identity" identityMat4 bindSkin
  let arm = Transform (Vec3 3 0 0) identityRotation unitScale
  chain <- success (makeRig [JointSpec Nothing identityTransform, JointSpec (Just (Joint 0)) arm])
  let rest = bindPose chain
  turned <- success (poseWith rest [(Joint 0, Transform (Vec3 0 0 0) (rotationZ (pi / 2)) unitScale)])
  between <- success (interpolatePose 0.5 rest turned)
  middle <- modelJoint between 1
  let armComponent = 3 / sqrt 2
  checkV4 "local interpolation keeps the arm radius" (Vec4 armComponent armComponent 0 1)
    (transformVec4 middle (Vec4 0 0 0 1))
  check "endpoints and outside samples pick the corresponding pose"
    (interpolatePose (-2) rest turned == Right rest && interpolatePose 2 rest turned == Right turned)
  check "a NaN presentation fraction uses the earlier pose" (interpolatePose (0 / 0) rest turned == Right rest)
  let chainLength = 10000
      step = Transform (Vec3 1 0 0) identityRotation unitScale
  deep <- success (makeRig (JointSpec Nothing step : [JointSpec (Just (Joint n)) step | n <- [0 .. chainLength - 2]]))
  deepest <- modelJoint (bindPose deep) (chainLength - 1)
  checkV4 "a long parent-first hierarchy reaches its final joint" (Vec4 (fromIntegral chainLength) 0 0 1)
    (transformVec4 deepest (Vec4 0 0 0 1))

worldPlacementChecks :: IO ()
worldPlacementChecks = do
  let right = Transform (Vec3 2 0 0) identityRotation unitScale
      left = Transform (Vec3 (-2) 0 0) identityRotation unitScale
  wingRig <- success (makeRig
    [JointSpec Nothing identityTransform, JointSpec (Just (Joint 0)) right, JointSpec (Just (Joint 0)) left])
  wingPose <- success (poseWith (bindPose wingRig)
    [(Joint 1, Transform (Vec3 2 0 0) (rotationZ (pi / 2)) unitScale)])
  rightWing <- modelJoint wingPose 1
  leftWing <- modelJoint wingPose 2
  let firstWorld = translateMat4 (Vec3 4 1 5)
      secondWorld = translateMat4 (Vec3 (-10) 3 7) `multiplyMat4` rotateYMat4 (pi / 2)
      rightTip world = transformVec4 (world `multiplyMat4` rightWing) (Vec4 1 0 0 1)
      leftTip world = transformVec4 (world `multiplyMat4` leftWing) (Vec4 (-1) 0 0 1)
  checkV4 "first world sees the twisted wing" (Vec4 6 2 5 1) (rightTip firstWorld)
  checkV4 "first world sees the other wing level" (Vec4 1 1 5 1) (leftTip firstWorld)
  checkV4 "second world carries the same right twist" (Vec4 (-10) 4 5 1) (rightTip secondWorld)
  checkV4 "second world carries the same level left wing" (Vec4 (-10) 3 10 1) (leftTip secondWorld)

skinChecks :: IO ()
skinChecks = do
  let shifted rotation scaling x = Transform (Vec3 x 0 0) rotation scaling
      rigChild = shifted identityRotation unitScale 1
  rig <- success (makeRig [JointSpec Nothing identityTransform, JointSpec (Just (Joint 0)) rigChild])
  pose <- success (poseWith (bindPose rig) [(Joint 1, shifted identityRotation (Vec3 2 1 1) 2)])
  palette <- success (skinPalette pose)
  let uv = Vec2 0.2 0.7
      color = Color 0.3 0.6 0.7 0.8
      extra = Vec2 0.75 9
      normal = Vec3 1 1 0
      a = VertexWithDetails (Vec3 2 1 0) uv color normal extra
      b = Vertex 0 0 0 1 0 color
      c = VertexWithNormal (Vec3 1 (-1) 0) uv color normal
      vertices = [a, b, c]
      weights = [[Influence (Joint 0) 1, Influence (Joint 1) 3], [Influence (Joint 0) 2], [Influence (Joint 1) 5]]
  source <- success (meshData vertices [2, 0, 1])
  bound <- success (bindMesh rig source weights)
  check "weights are normalized once in vertex order"
    (skinInfluences bound == [[Influence (Joint 0) 0.25, Influence (Joint 1) 0.75], [Influence (Joint 0) 1], [Influence (Joint 1) 1]])
  deformed <- success (skinMesh palette bound)
  check "skinning retains triangle indices" (meshIndices deformed == [2, 0, 1])
  case meshVertices deformed of
    [da, db, dc] -> do
      let (pa, uva, ca, na) = vertexValues da
          (pb, uvb, cb, nb) = vertexValues db
          (pc, _, _, nc) = vertexValues dc
      checkV3 "two-joint weighted position" (Vec3 3.5 1 0) pa
      checkV3 "implicit source normal remains usable" (Vec3 0 1 0) nb
      checkV3 "root-only position" (Vec3 0 0 0) pb
      checkV3 "single-joint weighted position" (Vec3 2 (-1) 0) pc
      checkV3 "normal stays perpendicular to the scaled tangent" (Vec3 (4 / sqrt 65) (7 / sqrt 65) 0) na
      checkV3 "a single scaled joint also uses a normal covector" (Vec3 (1 / sqrt 5) (2 / sqrt 5) 0) nc
      check "skinning retains UVs, color, and extra attributes"
        (uva == uv && ca == color && vertexExtra da == extra && uvb == Vec2 1 0 && cb == color)
      shaderPackingChecks palette a pa
    _ -> fail "skinning changed vertex count"
  reflected <- success (poseWith (bindPose rig) [(Joint 0, shifted identityRotation (Vec3 (-2) 1 1) 0)])
  reflectedPalette <- success (skinPalette reflected)
  reflectedSkin <- success (skinMesh reflectedPalette bound)
  case meshVertices reflectedSkin of
    (vertex : _) -> do
      let (position, _, _, reflectedNormal) = vertexValues vertex
      checkV3 "reflected positions retain the sign of scale" (Vec3 (-4) 1 0) position
      checkV3 "reflected normals retain the sign of the inverse determinant"
        (Vec3 (-1 / sqrt 5) (2 / sqrt 5) 0) reflectedNormal
    _ -> fail "empty reflected mesh"
  collapsed <- success (poseWith (bindPose rig) [(Joint 0, shifted identityRotation (Vec3 0 1 1) 0)])
  collapsedPalette <- success (skinPalette collapsed)
  collapsedSkin <- success (skinMesh collapsedPalette bound)
  case meshVertices collapsedSkin of
    (vertex : _) -> do
      let (position, _, _, collapsedNormal) = vertexValues vertex
      checkV3 "collapsed positions stay finite" (Vec3 0 1 0) position
      checkV3 "a rank-two map keeps the surviving tangent plane's normal" (Vec3 1 0 0) collapsedNormal
    _ -> fail "empty collapsed mesh"

shaderPackingChecks :: SkinPalette -> Vertex -> Vec3 -> IO ()
shaderPackingChecks palette source expected = do
  case traverse Shader.uniformSlot [0 .. 5] of
    Just [x0, y0, z0, x1, y1, z1] -> do
      let values = zip [x0, y0, z0, x1, y1, z1] (paletteRows palette)
          uniforms slot = maybe (Vec4 0 0 0 0) id (lookup slot values)
          shader = Shader.VertexShader (Shader.Homogeneous (position x0 x1 y0 y1 z0 z1)) Shader.VertexUV Shader.VertexColor
          projected = Shader.resultClipPosition (Shader.evaluateVertexWith shader uniforms identityMat4 source)
      checkV4 "shader receives the same blended position through six packed rows" (point expected) projected
    _ -> fail "six uniform slots are required for the packing witness"
  where
    position :: Shader.UniformSlot -> Shader.UniformSlot -> Shader.UniformSlot -> Shader.UniformSlot
             -> Shader.UniformSlot -> Shader.UniformSlot -> Shader.Expr local 'Shader.VertexStage Vec3
    position x0 x1 y0 y1 z0 z1 = Shader.MakeVec3 (component x0 x1) (component y0 y1) (component z0 z1)
    component firstSlot secondSlot =
      let weight = Shader.Component Shader.X2 Shader.VertexExtra
          packedRow = Shader.FloatBinary Shader.Float4 Shader.AddF
            (Shader.ScaleVector Shader.Vector4 (Shader.Uniform firstSlot) (1 - weight))
            (Shader.ScaleVector Shader.Vector4 (Shader.Uniform secondSlot) weight)
      in Shader.Dot Shader.Vector4 packedRow (Shader.Homogeneous Shader.VertexPosition)
    point (Vec3 x y z) = Vec4 x y z 1

rejectionChecks :: IO ()
rejectionChecks = do
  check "zero quaternion rejected" (quaternionRotation (Vec4 0 0 0 0) == Left InvalidQuaternion)
  check "nonfinite angle rejected" (axisAngle (Vec3 0 0 1) (1 / 0) == Left NonFiniteAngle)
  check "empty skeleton rejected" (makeRig [] == Left EmptyRig)
  check "cycle / forward reference rejected"
    (makeRig [JointSpec (Just (Joint 1)) identityTransform, JointSpec (Just (Joint 0)) identityTransform]
       == Left (ParentMustPrecede (Joint 0) (Joint 1)))
  check "singular inverse bind rejected"
    (makeRig [JointSpec Nothing (Transform (Vec3 0 0 0) identityRotation (Vec3 0 1 1))] == Left (InvalidInverseBind (Joint 0)))
  rig <- success (makeRig [JointSpec Nothing identityTransform])
  other <- success (makeRig [JointSpec Nothing (Transform (Vec3 1 0 0) identityRotation unitScale)])
  check "poses of equal joint count with different binds cannot blend"
    (interpolatePose 0.5 (bindPose rig) (bindPose other) == Left IncompatiblePoses)
  check "missing joint is an explicit pose error"
    (poseWith (bindPose rig) [(Joint (-1), identityTransform)] == Left (UnknownJoint (Joint (-1))))
  check "duplicate overrides are rejected"
    (poseWith (bindPose rig) (replicate 2 (Joint 0, identityTransform)) == Left (RepeatedJoint (Joint 0)))
  check "nonfinite pose input fails before producing a model matrix"
    (makePose rig [Transform (Vec3 (0 / 0) 0 0) identityRotation unitScale] == Left (InvalidModelTransform (Joint 0)))
  let source = Vertex 0 0 0 0 0 (Color 1 1 1 1)
  triangle <- success (meshData [source] [0, 0, 0])
  check "zero total weight rejected" (bindMesh rig triangle [[Influence (Joint 0) 0]] == Left (UnweightedVertex 0))
  check "negative weights rejected" (bindMesh rig triangle [[Influence (Joint 0) (-1)]] == Left (InvalidWeight 0 (Joint 0)))
  check "missing joint is an explicit skin error"
    (bindMesh rig triangle [[Influence (Joint 1) 1]] == Left (InvalidWeightJoint 0 (Joint 1)))
  check "weight count must match geometry" (bindMesh rig triangle [] == Left (WeightCountMismatch 1 0))
  bound <- success (bindMesh rig triangle [[Influence (Joint 0) 1]])
  otherPalette <- success (skinPalette (bindPose other))
  check "a palette from a different bind is rejected" (skinMesh otherPalette bound == Left SkinRigMismatch)

finiteVertexChecks :: IO ()
finiteVertexChecks = do
  let source x = VertexWithDetails (Vec3 x x x) (Vec2 x x) (Color x x x x) (Vec3 x x x) (Vec2 x x)
      forValue x = meshData [source x] [0, 0, 0]
      subnormal = encodeFloat 1 (-149)
      largest = encodeFloat 16777215 104
  forM_ [0, -0, subnormal, -subnormal, largest, -largest] $ \x ->
    check "finite mesh input includes signed zeros, subnormals and finite extremes"
      (either (const False) (const True) (forValue x))
  forM_ [0 / 0, 1 / 0, -1 / 0] $ \x -> do
    check "nonfinite mesh inputs are rejected" (forValue x == Left (InvalidVertex 0))
    let brokenExtra = VertexWithDetails (Vec3 0 0 0) (Vec2 0 0) (Color 1 1 1 1) (Vec3 0 1 0) (Vec2 x 0)
    check "nonfinite extra attributes are rejected" (meshData [brokenExtra] [0, 0, 0] == Left (InvalidVertex 0))
  check "validation reports the first offending vertex in mesh order"
    (meshData [source 0, source (0 / 0), source (1 / 0)] [0, 1, 2] == Left (InvalidVertex 1))

rotationMatrix :: Rotation -> Mat4
rotationMatrix rotation = transformMatrix (Transform (Vec3 0 0 0) rotation unitScale)

unitScale :: Vec3
unitScale = Vec3 1 1 1

modelJoint :: Pose -> Int -> IO Mat4
modelJoint pose n = required "model joint" (jointMatrix (modelMatrices pose) (Joint n))

required :: String -> Maybe a -> IO a
required description = maybe (fail description) pure

success :: Show e => Either e a -> IO a
success = either (fail . show) pure

checkMat :: String -> Mat4 -> Mat4 -> IO ()
checkMat description expected observed =
  mapM_ (uncurry (checkV4 description)) (zip (mat4Columns expected) (mat4Columns observed))

checkV4 :: String -> Vec4 -> Vec4 -> IO ()
checkV4 description expected@(Vec4 x y z w) observed@(Vec4 a b c d) =
  check (description ++ " expected " ++ show expected ++ " received " ++ show observed)
    (near x a && near y b && near z c && near w d)

checkV3 :: String -> Vec3 -> Vec3 -> IO ()
checkV3 description expected@(Vec3 x y z) observed@(Vec3 a b c) =
  check (description ++ " expected " ++ show expected ++ " received " ++ show observed)
    (near x a && near y b && near z c)

near :: Float -> Float -> Bool
near a b = abs (a - b) <= 2e-5 * max 1 (abs a)

check :: String -> Bool -> IO ()
check description passed = unless passed (fail description)
