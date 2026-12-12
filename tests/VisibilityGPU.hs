{-# LANGUAGE DataKinds #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word32, Word64)
import GameIO.Graphics
import GameIO.Graphics.Shader
import GameIO.Graphics.Visibility

main :: IO ()
main = withOffscreenRenderer $ \renderer ->
  bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target ->
  bracket (createInstanceTemplate renderer corners) (destroyInstanceTemplate renderer) $ \template ->
  bracket (createMaterial renderer (material WorldDepth)) (destroyMaterial renderer) $ \opaque ->
  bracket (createMaterial renderer (material WorldAlpha)) (destroyMaterial renderer) $ \alpha -> do
    putStrLn (rendererAdapterName renderer)
    verify renderer target template opaque alpha

verify :: Renderer -> RenderTarget -> InstanceTemplate -> Material -> Material -> IO ()
verify renderer target template opaque alpha = do
  front <- part 1 1 (Vec3 0 0 (-0.2)) 0.31 0.31 (255, 0, 0, 255)
  interior <- part 2 0 (Vec3 0 0 (-0.55)) 0.32 0.32 (0, 255, 0, 255)
  farMarker <- part 3 0 (Vec3 4 0 (-0.4)) 0.25 0.25 (255, 255, 0, 255)
  beam <- part 4 0 (Vec3 5 (-0.7) (-0.4)) 5.4 0.08 (0, 80, 255, 255)
  cloud <- forM [0 .. 16383 :: Int] $ \index ->
    part (fromIntegral index + 5) 0
      (Vec3 (12 + fromIntegral (index `rem` 128) / 32) (fromIntegral (index `quot` 128) / 32 - 2) (-0.35))
      0.007 0.007 (120, 95, 180, 255)
  let parts = front : interior : farMarker : beam : cloud
      scene = buildScene parts
      photo draws = renderOffscreenReadback renderer [RenderPass target (Frame (Color 0 0 0 1) draws [])] target
      drawRange clip range = WorldGenerate template (rangeCount range)
        (\index -> maybe invisibleInstance partPayload (rangePart range index)) opaque inputs clip
      drawRanges clip volume layers = map (drawRange clip) (visibleRanges volume layers scene)
      alphaDraw clip ordered = WorldStream template (map partPayload ordered) alpha inputs clip
      instances = do
        report <- rendererLastReport renderer
        case fmap reportPasses report of
          Just [pass] -> pure (passInstances pass)
          _ -> fail "The single offscreen pass should produce an instance count"

  viewA <- camera 0
  viewB <- camera 4
  projection <- success (orthographicMat4 2 (fromIntegral width / fromIntegral height) 0 1)
  let clipA = multiplyMat4 projection viewA
      clipB = multiplyMat4 projection viewB
  volumeA <- success (frustum clipA)
  volumeB <- success (frustum clipB)
  let selectA = drawRanges clipA volumeA allLayers
      selectB = drawRanges clipB volumeB allLayers
  forM_ [(clipA, selectA, 3), (clipB, selectB, 2)] $ \(clip, selected, expectedCount) -> do
    baseline <- photo [WorldStream template (map partPayload parts) opaque inputs clip]
    originalCount <- instances
    culled <- photo selected
    culledCount <- instances
    assert "selected generated stream equals the complete stream pixel-for-pixel" (baseline == culled)
    assert "only the selected instances reach the Vulkan pass" (originalCount == length parts && culledCount == expectedCount)
    putStrLn ("Byte-identical RGBA8 with " ++ show originalCount ++ " -> " ++ show culledCount ++ " instances")

  exterior <- photo selectA
  cameraB <- photo selectB
  lookInside <- photo (drawRanges clipA volumeA (LayerFilter Nothing 1))
  pixel exterior 64 48 [255, 0, 0, 255]
  pixel cameraB 64 48 [255, 255, 0, 255]
  pixel lookInside 64 48 [0, 255, 0, 255]
  pixel lookInside 64 81 [0, 80, 255, 255]

  -- The alpha inputs arrive near-first. Turn the camera's depth ordering into
  -- the opposite submission order, then test blend results against pixel values.
  nearGlass <- part 5 0 (Vec3 0.8 0 (-0.35)) 0.2 0.2 (255, 0, 0, 128)
  farGlass <- part 6 0 (Vec3 0.8 0 (-0.65)) 0.2 0.2 (0, 0, 255, 128)
  blocker <- part 7 0 (Vec3 0.8 0 (-0.5)) 0.2 0.2 (0, 255, 0, 255)
  let glass = visibleRanges volumeA allLayers (buildScene [nearGlass, farGlass])
  ordered <- success (backToFront viewA glass)
  twoLayers <- photo [alphaDraw clipA ordered]
  pixel twoLayers 102 48 [128, 0, 64, 255]
  throughOpaque <- photo [WorldStream template [partPayload blocker] opaque inputs clipA, alphaDraw clipA ordered]
  pixel throughOpaque 102 48 [128, 127, 0, 255]
  putStrLn "Verified independent views, per-part masking, an off-center beam, and alpha order with opaque depth"

part :: Word32 -> Word64 -> Vec3 -> Float -> Float -> (Word8, Word8, Word8, Word8) -> IO (Part InstanceData)
part tag layers (Vec3 x y z) halfWidth halfHeight tint = do
  box <- success (bounds (Vec3 (x - halfWidth) (y - halfHeight) z) (Vec3 (x + halfWidth) (y + halfHeight) z))
  pure (Part box layers (InstanceData (Vec4 x y z 1) (Vec4 halfWidth halfHeight 0 0) tint tag))

camera :: Float -> IO Mat4
camera x = success (lookAtMat4 (Vec3 x 0 0) (Vec3 x 0 (-1)) (Vec3 0 1 0))

width, height :: Int
width = 128
height = 96

corners :: [Vec3]
corners = [Vec3 x y 0 | (x, y) <- [(-1,-1), (1,-1), (1,1), (-1,-1), (1,1), (-1,1)]]

inputs :: ShaderInputs
inputs = ShaderInputs [] []

invisibleInstance :: InstanceData
invisibleInstance = InstanceData (Vec4 0 0 2 1) (Vec4 0 0 0 0) (0, 0, 0, 0) 0

material :: PipelineMode -> MaterialConfig
material mode = MaterialConfig mode vertex (FragmentShader InterpolatedColor)
  where
    root = MakeVec3 (Component X4 InstanceRoot) (Component Y4 InstanceRoot) (Component Z4 InstanceRoot)
    corner = MakeVec3 (scaled X3 X4) (scaled Y3 Y4) 0
    scaled axis size = FloatBinary Float1 MultiplyF (Component axis VertexPosition) (Component size InstanceParameters)
    vertex = VertexShader (Transform (Homogeneous (FloatBinary Float3 AddF root corner))) (MakeVec2 0 0) InstanceColor

pixel :: FramePixels -> Int -> Int -> [Word8] -> IO ()
pixel pixels x y expected = do
  let rgba = BS.unpack (BS.take 4 (BS.drop ((y * pixelWidth pixels + x) * 4) (pixelRGBA8 pixels)))
      sameChannel a b = abs (fromIntegral a - fromIntegral b :: Int) <= 1
  assert ("Expected pixel " ++ show (x, y, expected) ++ ", read " ++ show rgba)
    (length rgba == 4 && and (zipWith sameChannel rgba expected))

success :: Show error => Either error a -> IO a
success = either (fail . show) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
