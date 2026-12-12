{-# LANGUAGE DataKinds #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Lazy
import GameIO.Graphics
import GameIO.Graphics.Shader
import GameIO.Platform (Window, WindowConfig(..), pollWindowEvents, withWindowVisibility)
import System.Environment (getArgs)

data Probe = Probe String Int (Maybe (Color, Float))

data Scene = Scene
  { sceneName :: String
  , geometryDepth :: Float
  , subjectShader :: FragmentShader
  , probes :: [Probe]
  }

main :: IO ()
main = do
  slot <- maybe (fail "Missing test uniform slot") pure (uniformSlot 0)
  limit <- maybe (fail "Missing test loop limit") pure (loopLimit 4)
  let scenes = diagnosticScenes slot limit
  arguments <- getArgs
  case arguments of
    [] -> checkGPU scenes
    ["--emit-shaders", directory] -> emitShaders directory scenes
    _ -> fail "Usage: shader-check [--emit-shaders DIR]"

diagnosticScenes :: UniformSlot -> LoopLimit -> [Scene]
diagnosticScenes slot limit =
  [ Scene "depth" 0.75 (DepthFragmentShader replacementDepth color)
      [Probe "near replacement" 26 (Just (leftColor, 0.25)), rightProbe]
  , Scene "masked-depth" 0.125 (MaskedDepthFragmentShader discard replacementDepth color)
      [ Probe "discard" 10 Nothing
      , Probe "near replacement" 26 (Just (leftColor, 0.25))
      , rightProbe
      ]
  ]
  where
    color = controlFlowColor slot limit
    discard = Compare Less fragmentX 20
    leftColor = Color 0.5 0.4375 0.4375 1
    rightColor = Color 0.25 0.25 0.4375 1
    rightProbe = Probe "far replacement" 74 (Just (rightColor, 0.75))

fragmentX :: Expr local 'FragmentStage Float
fragmentX = Component X4 FragmentCoordinates

leftSide :: Expr local 'FragmentStage Bool
leftSide = Compare Less fragmentX 48

replacementDepth :: Expr local 'FragmentStage Float
replacementDepth = If Float1 leftSide 0.25 0.75

controlFlowColor :: UniformSlot -> LoopLimit -> Expr local 'FragmentStage Vec4
controlFlowColor slot limit = MakeVec4 red green (branchTerm + loopTerm) 1
  where
    factors = Uniform slot
    branchTerm = Component X4 factors * 0.5 + 0.125
    loopTerm = Component Y4 factors / 8
    red = If Float1 leftSide (branchTerm + 0.125) (branchTerm - 0.125)
    iterations = CountFromFloat (If Float1 leftSide (Component Z4 factors) 0)
    -- The sibling arms and the blue output repeat these terms across control-flow boundaries.
    green = foldCount Float1 limit iterations 0.25 $ \index total ->
      total + If Float1 (Compare Less (UnsignedFloat index) 1) loopTerm (2 * loopTerm)

depthPreview :: FragmentShader
depthPreview = FragmentShader $
  letExpr (Component X4 (SampleAt Texture0 InterpolatedUV)) $ \z -> MakeVec4 z z z 1

uniformValues :: Vec4
uniformValues = Vec4 0.5 0.5 2 0

clearColor, white, occluderColor :: Color
clearColor = Color 0.0625 0.125 0.1875 1
white = Color 1 1 1 1
occluderColor = Color 0.125 0.75 0.3125 1

occluderDepth :: Float
occluderDepth = 0.5

targetWidth, targetHeight, panelX, colorY, depthY, probeY :: Int
targetWidth = 96
targetHeight = 48
panelX = 16
colorY = 8
depthY = 64
probeY = 20

checkGPU :: [Scene] -> IO ()
checkGPU scenes =
  withWindowVisibility False (WindowConfig "Shader GPU verification" 160 128) $ \window ->
    withRenderer window $ \renderer -> do
      putStrLn ("adapter " ++ rendererAdapterName renderer)
      bracket (createRenderTarget renderer RGBA8 targetWidth targetHeight) (destroyRenderTarget renderer) $ \target ->
        withMaterial renderer OverlayReplace depthPreview $ \preview ->
          withQuadMesh renderer occluderDepth occluderColor $ \occluder -> do
            let screen = Frame clearColor []
                  [ OverlayBatch (Just (renderTargetTexture target)) (panel colorY)
                  , OverlayBatchWith Nothing preview (ShaderInputs [(Texture0, renderTargetDepth target)] []) (panel depthY)
                  ]
            forM_ scenes $ checkScene window renderer target screen (WorldDraw occluder Nothing identityMat4)

checkScene :: Window -> Renderer -> RenderTarget -> Frame -> WorldDraw -> Scene -> IO ()
checkScene window renderer target screen occluder scene = do
  let shader = subjectShader scene
  forM_ (probes scene) $ \(Probe label x expected) -> do
    let quad = fragmentQuad (geometryDepth scene) x probeY
    let observed = evaluateFragmentWithDepth shader (\_ _ -> white) (const uniformValues) quad
    unless (observed == expected) $
      fail (context label ++ " CPU expected " ++ show expected ++ " observed " ++ show observed)
    let colorOnly = evaluateFragment shader (\_ _ -> white) (const uniformValues) quad
    unless (colorOnly == fmap fst expected) $
      fail (context label ++ " CPU color projection expected " ++ show (fmap fst expected) ++ " observed " ++ show colorOnly)
  withMaterial renderer WorldDepth shader $ \material ->
    withQuadMesh renderer (geometryDepth scene) white $ \mesh -> do
      let subject = WorldDrawWith mesh material (ShaderInputs [] [uniformValues]) identityMat4
      let background = (occluderColor, occluderDepth)
      let arrangements =
            [ ("subject alone", [subject], (clearColor, 1))
            , ("occluder first", [occluder, subject], background)
            , ("subject first", [subject, occluder], background)
            ]
      forM_ arrangements $ \(order, draws, fallback@(_, fallbackDepth)) -> do
        pixels <- readPresented window renderer [RenderPass target (Frame clearColor draws [])] screen
        forM_ (probes scene) $ \(Probe label x expected) -> do
          let (color, z) = case expected of
                Just (rgba, depth) | depth < fallbackDepth -> (rgba, depth)
                _ -> fallback
          let at = context (order ++ ", " ++ label)
          expectPixel pixels (at ++ " color") (panelX + x) (colorY + probeY) color
          expectPixel pixels (at ++ " depth") (panelX + x) (depthY + probeY) (Color z z z 1)
      putStrLn (context "CPU reference, GPU color and D32 depth passed in all draw orders")
  where
    context label = sceneName scene ++ " / " ++ label

withMaterial :: Renderer -> PipelineMode -> FragmentShader -> (Material -> IO a) -> IO a
withMaterial renderer mode fragment = bracket
  (createMaterial renderer (MaterialConfig mode defaultVertexShader fragment))
  (destroyMaterial renderer)

withQuadMesh :: Renderer -> Float -> Color -> (Mesh -> IO a) -> IO a
withQuadMesh renderer z color draw = do
  let corners =
        [ Vertex (-1) (-1) z 0 0 color, Vertex 1 (-1) z 1 0 color
        , Vertex 1 1 z 1 1 color, Vertex (-1) 1 z 0 1 color
        ]
  mesh <- either (fail . show) pure (meshData corners [0, 1, 2, 0, 2, 3])
  bracket (createMesh renderer mesh) (destroyMesh renderer) draw

panel :: Int -> [Vertex]
panel top = [tl, tr, br, tl, br, bl]
  where
    tl = corner panelX top 0 0
    tr = corner (panelX + targetWidth) top 1 0
    br = corner (panelX + targetWidth) (top + targetHeight) 1 1
    bl = corner panelX (top + targetHeight) 0 1
    corner x y u v = Vertex (fromIntegral x) (fromIntegral y) 0 u v white

fragmentQuad :: Float -> Int -> Int -> FragmentQuad
fragmentQuad z x y = FragmentQuad (point x y) (point (x + 1) y) (point x (y + 1)) (point (x + 1) (y + 1))
  where
    point column row =
      let cx = fromIntegral column + 0.5
          cy = fromIntegral row + 0.5
          u = cx / fromIntegral targetWidth
          v = cy / fromIntegral targetHeight
          position = Vec3 (2 * u - 1) (2 * v - 1) z
          normal = Vec3 0 1 0
      in FragmentSample (Vec2 u v) white position normal position normal (Vec2 0 0) (Vec4 cx cy z 1) False

readPresented :: Window -> Renderer -> [RenderPass] -> Frame -> IO FramePixels
readPresented window renderer passes screen = loop (120 :: Int)
  where
    loop attempts = do
      _ <- pollWindowEvents window
      result <- renderPassesReadback renderer passes screen
      case result of
        (FramePresented, Just pixels) -> pure pixels
        (status, _) | attempts == 1 -> fail ("No shader readback returned, final frame status " ++ show status)
        _ -> threadDelay 2000 >> loop (attempts - 1)

expectPixel :: FramePixels -> String -> Int -> Int -> Color -> IO ()
expectPixel pixels label x y (Color r g b a) = do
  let width = pixelWidth pixels
  let height = pixelHeight pixels
  unless (x >= 0 && x < width && y >= 0 && y < height) $
    fail (label ++ " outside " ++ show (width, height) ++ " at " ++ show (x, y))
  let offset = 4 * (y * width + x)
  let actual = map fromIntegral $ BS.unpack $ BS.take 4 $ BS.drop offset (pixelRGBA8 pixels)
  let expected = map (round . (* 255)) [r, g, b, a] :: [Int]
  -- Allow one code value for UNORM conversion and color sampling.
  unless (length actual == 4 && and (zipWith (\observed wanted -> abs (observed - wanted) <= 1) actual expected)) $
    fail (label ++ " at " ++ show (x, y) ++ " expected " ++ show expected ++ " observed " ++ show actual)

emitShaders :: FilePath -> [Scene] -> IO ()
emitShaders directory scenes = do
  let write name = Lazy.writeFile (directory ++ "/" ++ name) . Builder.toLazyByteString . foldMap Builder.word32LE
  write "default.vert.spv" (compileVertexShader defaultVertexShader)
  write "default.frag.spv" (compileFragmentShader defaultFragmentShader)
  write "depth-preview.frag.spv" (compileFragmentShader depthPreview)
  forM_ scenes $ \scene ->
    write (sceneName scene ++ ".frag.spv") (compileFragmentShader (subjectShader scene))
