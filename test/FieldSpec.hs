module Main (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, replicateM_, unless, void)
import Data.Bits ((.&.), shiftR, xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Lazy
import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Word (Word32, Word64)
import GameIO.Graphics
import GameIO.Graphics.Shader
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)

main :: IO ()
main = do
  slot <- maybe (fail "Field uniform slot is missing") pure (uniformSlot 0)
  args <- getArgs
  case args of
    [] -> withScene slot (verify slot)
    ["--bench"] -> withScene slot benchmark
    ["--spirv", prefix] -> do
      let write suffix words32 = Builder.writeFile (prefix ++ suffix) (foldMap Builder.word32LE words32)
      write "-indexed.spv" (compileVertexShader (fieldVertex slot))
      write "-stream.spv" (compileInstancedVertexShader (fieldVertex slot))
      write "-shift.spv" (compileVertexShader shiftVertex)
      write "-fragment.spv" (compileFragmentShader fragment)
    _ -> die "Usage: field-check [--bench | --spirv OUTPUT_PREFIX]"

columns, rows, width, height, total :: Int
columns = 512
rows = 256
width = columns * 2
height = rows * 2
total = columns * rows

clear :: Color
clear = Color 0 0 0 1

corners :: [Vec3]
corners = [Vec3 0 0 0.5, Vec3 1 0 0.5, Vec3 1 1 0.5, Vec3 0 1 0.5]

fragment :: FragmentShader
fragment = FragmentShader InterpolatedColor

fieldVertex :: UniformSlot -> VertexShader
fieldVertex slot = SurfaceVertexShader $
  letVertex (UnsignedBinary MultiplyU (UnsignedBinary Xor InstanceIndex seed) (UnsignedLiteral 0x85ebca6b)) $ \random ->
    let column = UnsignedFloat (UnsignedBinary ModuloU InstanceIndex divisor)
        row = UnsignedFloat (bitsAt InstanceIndex 9)
        xOffset = UnsignedFloat (bitAt random 9)
        timeOffset = UnsignedBinary MultiplyU time (bitsAt random 24)
        yOffset = UnsignedFloat (bitAt (UnsignedBinary Xor (bitsAt random 19) timeOffset) 0)
        blue = UnsignedFloat (bitAt random 29)
        tint = MakeVec4 (1 - blue) 0 blue 1
        position = VertexPosition + MakeVec3 (2 * column + xOffset) (2 * row + yOffset) 0
    in VertexOutputs (Transform (Homogeneous position)) VertexUV tint
         position VertexNormal VertexPosition VertexNormal VertexExtra
  where
    seed = SignedBits (Component Y4 (Uniform slot))
    time = SignedBits (Component X4 (Uniform slot))
    divisor = SignedBits (Component Z4 (Uniform slot))
    bitsAt a n = UnsignedBinary RightShift a (UnsignedLiteral n)
    bitAt a n = UnsignedBinary AndBits (bitsAt a n) (UnsignedLiteral 1)

referencePlacement :: Word32 -> Word32 -> Int -> (Int, Int, Bool)
referencePlacement tick seed index =
  (2 * x + left, 2 * y + bottom, number `shiftR` 29 .&. 1 == 1)
  where
    (y, x) = index `quotRem` columns
    number = (fromIntegral index `xor` seed) * 0x85ebca6b
    left = fromIntegral (number `shiftR` 9 .&. 1)
    bottom = fromIntegral (((number `shiftR` 19) `xor` (tick * (number `shiftR` 24))) .&. 1)

referenceRecord :: Word32 -> Word32 -> Int -> InstanceData
referenceRecord tick seed index =
  InstanceData (Vec4 (fromIntegral x) (fromIntegral y) 0 0) (Vec4 0 0 0 0) rgba (fromIntegral index)
  where
    (x, y, blue) = referencePlacement tick seed index
    rgba = if blue then (0, 0, 255, 255) else (255, 0, 0, 255)

referenceVertex :: VertexShader
referenceVertex = VertexShader (Transform (Homogeneous (VertexPosition + root))) VertexUV InstanceColor
  where
    root = MakeVec3 (Component X4 InstanceRoot) (Component Y4 InstanceRoot) (Component Z4 InstanceRoot)

referencePixels :: Word32 -> Word32 -> BS.ByteString
referencePixels tick seed = Lazy.toStrict (Builder.toLazyByteString (foldMap row [0 .. height - 1]))
  where
    blank = Builder.word32LE 0xff000000
    row y = foldMap (cell y) [0 .. columns - 1]
    cell y column
      | py /= y = blank <> blank
      | even px = pixel <> blank
      | otherwise = blank <> pixel
      where
        (px, py, blue) = referencePlacement tick seed ((y `quot` 2) * columns + column)
        pixel = Builder.word32LE (if blue then 0xffff0000 else 0xff0000ff)

withScene :: UniformSlot
          -> (Renderer -> RenderTarget -> Mesh -> InstanceTemplate -> Material -> Material -> Mat4 -> IO ())
          -> IO ()
withScene slot use = do
  let positions = [VertexWithNormal pos (Vec2 0 0) (Color 1 1 1 1) (Vec3 0 0 1) | pos <- corners]
  quad <- success (meshData positions [0,1,2,0,2,3])
  matrix <- success (pixelMat4 width height)
  let triangles = [Vec3 0 0 0.5, Vec3 1 0 0.5, Vec3 1 1 0.5, Vec3 0 0 0.5, Vec3 1 1 0.5, Vec3 0 1 0.5]
  withOffscreenRenderer $ \renderer ->
    bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target ->
      bracket (createMesh renderer quad) (destroyMesh renderer) $ \mesh ->
        bracket (createInstanceTemplate renderer triangles) (destroyInstanceTemplate renderer) $ \template ->
          bracket (createMaterial renderer (MaterialConfig WorldDepth (fieldVertex slot) fragment))
                  (destroyMaterial renderer) $ \field ->
            bracket (createMaterial renderer (MaterialConfig WorldDepth referenceVertex fragment))
                    (destroyMaterial renderer) $ \stream -> do
              putStrLn (rendererAdapterName renderer)
              use renderer target mesh template field stream matrix

withDraw :: RenderTarget -> WorldDraw -> [RenderPass]
withDraw target draw = [RenderPass target (Frame clear [draw] [])]

drawField :: Mesh -> InstanceCount -> Material -> Mat4 -> Word32 -> Word32 -> WorldDraw
drawField mesh count material matrix tick seed =
  WorldField mesh count material (ShaderInputs [] [settings tick seed]) matrix

drawStream :: InstanceTemplate -> Int -> Material -> Mat4 -> Word32 -> Word32 -> WorldDraw
drawStream template count material matrix tick seed =
  WorldGenerate template count (referenceRecord tick seed) material (ShaderInputs [] []) matrix

settings :: Word32 -> Word32 -> Vec4
settings tick seed = Vec4 (fromIntegral tick) (fromIntegral seed) (fromIntegral columns) 0

verify :: UniformSlot -> Renderer -> RenderTarget -> Mesh -> InstanceTemplate -> Material -> Material -> Mat4 -> IO ()
verify slot renderer target mesh template field stream matrix = do
  let largest = fromIntegral (maxBound :: Word32)
  assert "Negative instance count should fail" (instanceCount (-1) == Left (InvalidInstanceCount (-1)))
  assert "Largest Vulkan instance count should fit" (fmap instanceCountValue (instanceCount largest) == Right maxBound)
  assert "Instance count should never truncate" (instanceCount (largest + 1) == Left (InvalidInstanceCount (largest + 1)))
  count <- success (instanceCount total)
  let states = [(8, 0x10b081), (9, 0x10b081), (8, 0x70d180)]
      fieldPass tick seed = withDraw target (drawField mesh count field matrix tick seed)
  assert "Time and seed change the expected picture" $
    referencePixels 8 0x10b081 /= referencePixels 9 0x10b081 &&
    referencePixels 8 0x10b081 /= referencePixels 8 0x70d180
  forM_ states $ \(tick, seed) -> do
    checkEvaluator slot tick seed
    frame <- renderOffscreenReadback renderer (fieldPass tick seed) target
    checkPass renderer 1 0 total (2 * fromIntegral total)
    checkImage "Indexed field against the host pixel calculation" (referencePixels tick seed) frame
    baseline <- renderOffscreenReadback renderer
      (withDraw target (drawStream template total stream matrix tick seed)) target
    checkPass renderer 1 1 total (2 * fromIntegral total)
    checkImage "Indexed field against the generated stream" (pixelRGBA8 baseline) frame
  checkOtherDraws renderer target mesh template field matrix
  checkShifts renderer target mesh matrix
  checkDependencies renderer target mesh matrix
  putStrLn ("Matched all pixels for " ++ show total ++ " instances at two times and two seeds")

-- The low bit of (maxBound >> i) switches off at column 32. A driver
-- which masks the shift count to five bits would repeat the first stripe.
shiftVertex :: VertexShader
shiftVertex = VertexShader (Transform (Homogeneous position)) VertexUV (MakeVec4 red 1 blue 1)
  where
    position = VertexPosition + MakeVec3 (UnsignedFloat InstanceIndex) 0 0
    shiftBy n = UnsignedBinary RightShift (UnsignedLiteral maxBound) n
    red = UnsignedFloat (UnsignedBinary AndBits (shiftBy InstanceIndex) (UnsignedLiteral 1))
    blue = UnsignedFloat (shiftBy (UnsignedLiteral maxBound))

checkShifts :: Renderer -> RenderTarget -> Mesh -> Mat4 -> IO ()
checkShifts renderer target mesh matrix =
  bracket (createMaterial renderer (MaterialConfig WorldDepth shiftVertex fragment))
          (destroyMaterial renderer) $ \material -> do
    count <- success (instanceCount 65)
    let draw = WorldField mesh count material (ShaderInputs [] []) matrix
        origin = Vertex 0 0 0.5 0 0 (Color 1 1 1 1)
        host i = resultColor (evaluateVertexInstance shiftVertex i (\_ _ -> Color 1 1 1 1)
                   (const (Vec4 0 0 0 0)) identityMat4 origin Nothing)
    frame <- renderOffscreenReadback renderer (withDraw target draw) target
    forM_ [0..64] $ \i -> do
      let expected = if i < 32 then 1 else 0
      assert ("Unsigned shift on host and device by " ++ show i) $
        host i == Color expected 1 0 1 &&
        BS.take 4 (BS.drop (4 * fromIntegral i) (pixelRGBA8 frame))
          == BS.pack [if i < 32 then 255 else 0, 255, 0, 255]

checkEvaluator :: UniformSlot -> Word32 -> Word32 -> IO ()
checkEvaluator slot tick seed = do
  let index = total - 1
      origin = Vertex 0 0 0.5 0 0 (Color 1 1 1 1)
      parameters used = if used == slot then settings tick seed else Vec4 0 0 0 0
      noDivisor _ = Vec4 (fromIntegral tick) (fromIntegral seed) 0 0
      white _ _ = Color 1 1 1 1
      eval :: Int -> VertexResult
      eval n = evaluateVertexInstance (fieldVertex slot) (fromIntegral n) white parameters identityMat4 origin Nothing
      (x, y, blue) = referencePlacement tick seed index
      expectedTint = if blue then Color 0 0 1 1 else Color 1 0 0 1
      legacy = evaluateVertexSampled (fieldVertex slot) white parameters identityMat4 origin
                 (Just (referenceRecord tick seed index))
      noMod = evaluateVertexInstance (fieldVertex slot) (fromIntegral index) white noDivisor identityMat4 origin Nothing
      projectedX result = case resultClipPosition result of Vec4 vx _ _ _ -> vx
  assert "The explicit evaluator index controls vertex placement" $
    resultClipPosition (eval index) == Vec4 (fromIntegral x) (fromIntegral y) 0.5 1
      && resultColor (eval index) == expectedTint
  assert "The legacy evaluator uses index zero independently of an instance record's tag" $
    resultClipPosition legacy == resultClipPosition (eval 0)
  assert "A zero modulo divisor contributes zero to the column" $
    projectedX noMod == fromIntegral (x `rem` 2)

checkOtherDraws :: Renderer -> RenderTarget -> Mesh -> InstanceTemplate -> Material -> Mat4 -> IO ()
checkOtherDraws renderer target mesh template field matrix = do
  count <- success (instanceCount 2)
  let disabled = ShaderInputs [] [Vec4 0 0 0 0]
      capture draw = renderOffscreenReadback renderer (withDraw target draw) target
      indexed = WorldField mesh count field disabled matrix
      stream = WorldGenerate template 2 (const (referenceRecord 0 0 0)) field disabled matrix
  frame <- capture indexed
  let (x, y, blue) = referencePlacement 0 0 1
      redOrBlue = BS.pack (if blue then [0,0,255,255] else [255,0,0,255])
      offset = 4 * (y * width + x `rem` 2)
  assert "On the GPU a zero modulo divisor puts index one in column zero" $
    BS.take 4 (BS.drop offset (pixelRGBA8 frame)) == redOrBlue
  streamed <- capture stream
  checkImage "The stream pipeline reads its actual index even with identical host records" (pixelRGBA8 frame) streamed

checkDependencies :: Renderer -> RenderTarget -> Mesh -> Mat4 -> IO ()
checkDependencies renderer target mesh matrix =
  bracket (createRenderTarget renderer RGBA8 1 1) (destroyRenderTarget renderer) $ \source ->
    bracket (createMaterial renderer (MaterialConfig WorldDepth defaultVertexShader sampled))
            (destroyMaterial renderer) $ \material -> do
      zero <- success (instanceCount 0)
      one <- success (instanceCount 1)
      let inputs = ShaderInputs [(Texture0, renderTargetTexture source)] []
          picture count = withDraw target (WorldField mesh count material inputs matrix)
      empty <- renderOffscreenReadback renderer (picture zero) target
      checkPass renderer 0 0 0 0
      checkImage "Zero field leaves the clear color" (BS.pack (concat (replicate (width * height) [0,0,0,255]))) empty
      unread <- try (renderOffscreen renderer (picture one))
      case unread of
        Left (InvalidPass (SampleBeforeWrite _)) -> pure ()
        _ -> fail ("A live field must participate in target dependencies: " ++ show unread)
      let sourcePass = RenderPass source (Frame (Color 1 0 1 1) [] [])
      rendered <- renderOffscreenReadback renderer (sourcePass : picture one) target
      assert "A field can sample a target written earlier in the frame" $
        BS.take 4 (pixelRGBA8 rendered) == BS.pack [255,0,255,255]
  where
    sampled = FragmentShader (SampleAt Texture0 (MakeVec2 0.5 0.5))

checkPass :: Renderer -> Int -> Int -> Int -> Word64 -> IO ()
checkPass renderer draws streams instances triangles = do
  report <- rendererLastReport renderer
  case fmap reportPasses report of
    Just [pass] ->
      assert ("Unexpected counters: " ++ show pass) $
        passDrawCalls pass == draws && passStreams pass == streams
          && passInstances pass == instances && passTriangles pass == triangles
    _ -> fail "A single offscreen pass should produce one report"

checkImage :: String -> BS.ByteString -> FramePixels -> IO ()
checkImage label expected image = do
  let observed = pixelRGBA8 image
  assert (label ++ ": extent") (pixelWidth image == width && pixelHeight image == height)
  assert (label ++ ": RGBA8 mismatch") (observed == expected)

benchmark :: Renderer -> RenderTarget -> Mesh -> InstanceTemplate -> Material -> Material -> Mat4 -> IO ()
benchmark renderer target mesh template field stream matrix =
  forM_ [2048, total] $ \n -> do
    count <- success (instanceCount n)
    measure "field" n 0 (drawField mesh count field matrix)
    measure "generated" n 1 (drawStream template n stream matrix)
  where
    measure label n streams draw = do
      let passes tick = withDraw target (draw tick 0x10b081)
      replicateM_ 5 (void (prewarmOffscreen renderer (passes 0)))
      _ <- drainReports renderer
      forM_ [1 .. 60] (void . submitOffscreen renderer . passes)
      waitRenderer renderer
      checkPass renderer 1 streams n (2 * fromIntegral n)
      reports <- drainReports renderer
      assert "All measured submissions should produce a report" (length reports == 60)
      let prepareMs report = fromIntegral (framePrepareNSec (reportMetrics report)) / 1e6
          gpuMs report = (/ 1e6) <$> frameGPUNSec (reportMetrics report)
      printf "%s instances=%d draws=1 streams=%d host-instance-bytes=%d cpu-prepare-median-ms=%s gpu-median-ms=%s\n"
        label n streams (streams * n * instanceStride)
        (medianMS (map prepareMs reports)) (medianMS (mapMaybe gpuMs reports))

medianMS :: [Double] -> String
medianMS samples = case drop (length samples `div` 2) (sort samples) of
  midpoint : _ -> printf "%.4f" midpoint
  [] -> "unavailable"

success :: Show err => Either err value -> IO value
success = either (fail . show) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
