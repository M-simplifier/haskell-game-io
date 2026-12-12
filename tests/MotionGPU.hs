{-# LANGUAGE DataKinds #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import GameIO.Graphics
import GameIO.Graphics.Shader
import GameIO.Motion qualified as Motion

main :: IO ()
main = do
  let joint = Motion.Joint
      bind = Motion.identityTransform
      s = Vec3 1 1 1
      hinge = Motion.Transform (Vec3 0.25 0 0) Motion.identityRotation s
      moved = Motion.Transform (Vec3 0.5 0 0) Motion.identityRotation (Vec3 0.5 1 1)
      vertex x y w = VertexWithDetails (Vec3 x y 0.25) (Vec2 0 0) (Color 1 0 0 1) (Vec3 0 0 1) (Vec2 w 0)
      influence j = Motion.Influence (joint j)
      weights = [[influence 0 1], [influence 1 1], [influence 0 1, influence 1 1]]
  rig <- success (Motion.makeRig [Motion.JointSpec Nothing bind, Motion.JointSpec (Just (joint 0)) hinge])
  pose <- success (Motion.poseWith (Motion.bindPose rig) [(joint 1, moved)])
  palette <- success (Motion.skinPalette pose)
  source <- success (meshData [vertex (-0.75) (-0.5) 0, vertex 0.25 (-0.5) 1, vertex (-0.25) 0.5 0.5] [0, 1, 2])
  cpu <- success (Motion.bindMesh rig source weights >>= Motion.skinMesh palette)
  withOffscreenRenderer $ \renderer -> do
    putStrLn (rendererAdapterName renderer)
    bracket (createRenderTarget renderer RGBA8 96 64) (destroyRenderTarget renderer) $ \target ->
      bracket (createMesh renderer source) (destroyMesh renderer) $ \sourceMesh ->
        bracket (createMesh renderer cpu) (destroyMesh renderer) $ \cpuMesh -> do
          gpuVertex <- shader
          let fragment = FragmentShader InterpolatedColor
              frame mesh material uniforms = Frame (Color 0 0 1 1)
                [WorldDrawWith mesh material (ShaderInputs [] uniforms) identityMat4] []
              photograph mesh material uniforms = renderOffscreenReadback renderer
                [RenderPass target (frame mesh material uniforms)] target
          bracket (createMaterial renderer (MaterialConfig WorldDepth gpuVertex fragment)) (destroyMaterial renderer) $ \material ->
            bracket (createMaterial renderer (MaterialConfig WorldDepth defaultVertexShader fragment)) (destroyMaterial renderer) $ \reference -> do
              projected <- photograph sourceMesh material (Motion.paletteRows palette)
              standard <- photograph cpuMesh reference []
              atBind <- photograph sourceMesh reference []
              unless (pixelRGBA8 projected == pixelRGBA8 standard) (fail "GPU and CPU images differ")
              let red = BS.pack [255, 0, 0, 255]
                  blue = BS.pack [0, 0, 255, 255]
              -- The hinge shifts one corner from x=0.25 to x=0.5 in
              -- clip space. Pixel (66,20) was outside the bind triangle.
              expectPixel projected 66 20 red
              expectPixel atBind 66 20 blue
              -- Omitting the inverse bind would instead stretch the skin
              -- far enough to cover this pixel.
              expectPixel projected 72 20 blue
              expectPixel projected 14 32 blue
              putStrLn "GPU skinned positions matched CPU-deformed mesh in all 6144 pixels, with independent coverage witnesses."

shader :: IO VertexShader
shader = case traverse uniformSlot [0 .. 5] of
  Just [x0, y0, z0, x1, y1, z1] -> pure (VertexShader
    (Transform (Homogeneous (MakeVec3 (axis x0 x1) (axis y0 y1) (axis z0 z1)))) VertexUV VertexColor)
  _ -> fail "missing shader uniform slots"
  where
    axis a b =
      let w = Component X2 VertexExtra
          row = FloatBinary Float4 AddF (ScaleVector Vector4 (Uniform a) (1 - w)) (ScaleVector Vector4 (Uniform b) w)
      in Dot Vector4 row (Homogeneous VertexPosition)

pixel :: FramePixels -> Int -> Int -> BS.ByteString
pixel image x y = BS.take 4 (BS.drop (4 * (y * pixelWidth image + x)) (pixelRGBA8 image))

expectPixel :: FramePixels -> Int -> Int -> BS.ByteString -> IO ()
expectPixel image x y expected =
  unless (pixel image x y == expected) $ fail ("skinning coverage differs at " ++ show (x, y, pixel image x y))

success :: Show e => Either e a -> IO a
success = either (fail . show) pure
