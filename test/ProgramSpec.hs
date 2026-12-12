module Main (main) where

import Control.Exception (Exception, bracket, throwIO, try)
import Control.Monad (forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import GameIO.Graphics
import qualified GameIO.Graphics.Program as Program
import qualified GameIO.Graphics.Screen as Screen
import GameIO.Graphics.Shader
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      checkLayout
      withOffscreenRenderer verify
    ["--spirv", prefix] -> do
      ((vertexShader, fragmentShader), _) <- success (Program.compileBindings sceneBindings)
      let write suffix shader = Builder.writeFile (prefix ++ suffix) (foldMap Builder.word32LE shader)
      write "-vertex.spv" (compileVertexShader vertexShader)
      write "-fragment.spv" (compileFragmentShader fragmentShader)
    _ -> die "Usage: program-check [--spirv OUTPUT_PREFIX]"

data Optics = Optics !Texture !Vec4 !Mat4

data Scene = Scene
  { optics :: !Optics
  , filterTexture :: !Texture
  , movement :: !Vec4
  , tint :: !Vec4
  }

opticsBindings :: Program.Bindings Optics (TextureSlot, UniformSlot, Program.Mat4Slot)
opticsBindings = (,,)
  <$> Program.sampler (\(Optics image _ _) -> image)
  <*> Program.parameter (\(Optics _ shared _) -> shared)
  <*> Program.parameterMat4 (\(Optics _ _ matrix) -> matrix)

sceneBindings :: Program.Bindings Scene (VertexShader, FragmentShader)
sceneBindings = stages <$> Program.mapInputs optics opticsBindings
                       <*> Program.sampler filterTexture
                       <*> Program.parameter movement
                       <*> Program.parameter tint
  where
    stages (image, shared, matrix) filterSlot move color =
      ( VertexShader
          (MatrixVector (Program.uniformMat4 matrix)
            (Homogeneous (VertexPosition + MakeVec3
              (Component X4 (Uniform shared) + 3 * UnsignedFloat InstanceIndex)
              (Component Y4 (Uniform move))
              0)))
          VertexUV
          (SampleAt image (MakeVec2 0.5 0.5))
      , FragmentShader (MakeVec4
          (Component X4 InterpolatedColor)
          (Component Y4 (Uniform shared))
          (Component Z4 (Uniform color) *
           Component Z4 (SampleAt image (MakeVec2 0.5 0.5)) *
           Component Z4 (SampleAt filterSlot (MakeVec2 0.5 0.5)) *
           Component W4 (MatrixVector (Program.uniformMat4 matrix) (MakeVec4 0 0 0 1)))
          1)
      )

checkLayout :: IO ()
checkLayout = do
  let samplers count = sequenceA (replicate count (Program.sampler id))
      vecs count = sequenceA (replicate count (Program.parameter (const (Vec4 0 0 0 0))))
      mat = Program.parameterMat4 (const identityMat4)
      capacity = fromIntegral uniformSlots
      samplerCapacity = length ([minBound .. maxBound] :: [TextureSlot])
  _ <- success (Program.compileBindings (samplers samplerCapacity))
  expectError Program.TooManySamplers (Program.compileBindings (samplers (samplerCapacity + 1)))
  _ <- success (Program.compileBindings (vecs capacity))
  expectError Program.TooManyParameters (Program.compileBindings (vecs (capacity + 1)))
  _ <- success (Program.compileBindings (vecs (capacity - 4) *> mat))
  expectError Program.TooManyParameters (Program.compileBindings (vecs (capacity - 3) *> mat))
  expectError Program.TooManyParameters (Program.compileBindings (vecs (capacity - 4) *> mat *> vecs 1))
  let before = Vec4 17 18 19 20
      after = Vec4 3 2 1 0
      columns = [Vec4 1 2 3 4, Vec4 5 6 7 8, Vec4 9 10 11 12, Vec4 13 14 15 16]
      matrix = mat4FromColumns (Vec4 1 2 3 4) (Vec4 5 6 7 8) (Vec4 9 10 11 12) (Vec4 13 14 15 16)
      shape = Program.parameter fst *> Program.parameterMat4 snd *> Program.parameter (const after)
  (_, pack) <- success (Program.compileBindings (Program.mapInputs snd shape))
  let ShaderInputs images values = pack ((), (before, matrix))
  assert "A matrix writes all four columns between the adjacent vectors" $
    null images && values == before : columns ++ [after]
  where
    expectError expected result = case result of
      Left issue -> assert ("Unexpected layout error: " ++ show issue) (issue == expected)
      Right _ -> fail ("Expected an exhausted layout: " ++ show expected)

verify :: Renderer -> IO ()
verify renderer = do
  let capacity = fromIntegral uniformSlots
      excessive = sequenceA (replicate capacity (Program.parameter (const (Vec4 0 0 0 0)))) *> sceneBindings
  exhausted <- try (Program.withProgram renderer WorldDepth excessive (\_ -> fail "Unexpected callback" :: IO ()))
  assert "withProgram reports slot exhaustion" (exhausted == Left Program.TooManyParameters)
  quad <- success (meshData (map corner [(0,0), (1,0), (1,1), (0,1)]) [0,1,2,0,2,3])
  projection <- success (pixelMat4 width height)
  two <- success (instanceCount 2)
  bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target ->
    bracket (createMesh renderer quad) (destroyMesh renderer) $ \mesh ->
      withTexture [80,144,200,255] $ \image ->
        withTexture [7,33,128,255] $ \filterImage -> do
          let scene x y brightness shiftX shiftY green =
                Scene (Optics image (Vec4 x green 0 0)
                       (multiplyMat4 projection (translateMat4 (Vec3 shiftX shiftY 0))))
                  filterImage (Vec4 0 y 0 0) (Vec4 0 0 brightness 0)
              first = scene 3 4 1 1 2 0.25
              states = [(first, 4, 6, [80,64,100,255])
                       ,(scene 7 8 0.5 2 (-1) 0.75, 9, 7, [80,191,50,255])]
              extra = Program.parameter (const (Vec4 123 56 7 0)) *> sceneBindings
              capture frame = renderOffscreenReadback renderer [RenderPass target frame] target
              captureDraw draw = capture (Frame (Color 0 0 0 1) [draw] [])
          Program.withProgram renderer WorldDepth sceneBindings $ \program ->
            Program.withProgram renderer WorldDepth extra $ \shifted ->
              forM_ states $ \(input, x, y, color) -> do
                indexed <- captureDraw (Program.programDraw program mesh identityMat4 input)
                pixel indexed x y color
                pixel indexed (x + 3) y [0,0,0,255]
                raw <- captureDraw (WorldDrawWith mesh (Program.programMaterial shifted)
                                      (Program.bind shifted input) identityMat4)
                assert "Inserting a declaration preserves the complete indexed picture" (raw == indexed)
                field <- captureDraw (Program.programField shifted mesh two identityMat4 input)
                pixel field x y color
                pixel field (x + 3) y color
                requireFieldReport renderer
          verifyRelease renderer $ \program ->
            void (captureDraw (Program.programDraw program mesh identityMat4 first))
          let screenShader imageSlot gain =
                FragmentShader (Multiply (SampleAt imageSlot (MakeVec2 0.5 0.5)) (Uniform gain))
          Screen.withScreen renderer (screenShader <$> Screen.sampler id
            <*> Screen.parameter (const (Vec4 1 1 1 1))) $ \effect -> do
              picture <- capture (Screen.screen effect (width, height) image)
              pixel picture 0 0 [80,144,200,255]
              pixel picture (width - 1) (height - 1) [80,144,200,255]
  putStrLn (rendererAdapterName renderer ++ " verified shared world bindings, matrices, and the screen path")
  where
    corner (x, y) = Vertex x y 0.5 0 0 (Color 1 1 1 1)
    withTexture rgba = bracket (createTextureRGBA8 renderer 1 1 (BS.pack rgba)) (destroyTexture renderer)

data Abandon = Abandon deriving Show
instance Exception Abandon

verifyRelease :: Renderer -> (Program.Program Scene -> IO ()) -> IO ()
verifyRelease renderer draw = do
  saved <- newIORef Nothing
  abandoned <- try $ Program.withProgram renderer WorldDepth sceneBindings $ \program -> do
    draw program
    writeIORef saved (Just program)
    throwIO Abandon
  case abandoned of
    Left Abandon -> pure ()
    Right () -> fail "Expected the callback exception"
  escaped <- readIORef saved >>= maybe (fail "Missing callback handle") pure
  outcome <- try (draw escaped)
  assert "A callback exception releases the material" (outcome == Left ResourceReleased)

width, height :: Int
width = 32
height = 16

requireFieldReport :: Renderer -> IO ()
requireFieldReport renderer = do
  report <- rendererLastReport renderer
  case fmap reportPasses report of
    Just [pass] ->
      assert ("Unexpected field counters: " ++ show pass) $
        passDrawCalls pass == 1 && passInstances pass == 2 && passStreams pass == 0
    _ -> fail "Missing field report"

pixel :: FramePixels -> Int -> Int -> [Word8] -> IO ()
pixel image x y expected = do
  let actual = BS.unpack (BS.take 4 (BS.drop (4 * (y * pixelWidth image + x)) (pixelRGBA8 image)))
      approx a b = abs (fromIntegral a - fromIntegral b :: Int) <= 1
  assert ("Expected " ++ show expected ++ " at " ++ show (x, y) ++ ", got " ++ show actual) $
    length actual == length expected && and (zipWith approx expected actual)

success :: Show e => Either e a -> IO a
success = either (fail . show) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
