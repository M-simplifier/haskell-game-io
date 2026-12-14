-- Compare D32 samples before any quantization. Neither this fixture nor its
-- optional timings require a window or a swapchain.
module Main (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM, forM_, unless, void)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (mapMaybe)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import System.Environment (getArgs)
import Text.Printf (printf)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

data Key = Original | Shadow deriving (Eq,Ord,Show)
type Comparison = Screen (Texture,Texture,Texture,Texture)

-- Directly compare the two depth textures on the GPU. The cast must also
-- leave all four channels at the clear colour. Return the projected depth
-- in green as a second, independent witness that geometry was submitted.
comparison :: TextureSlot -> TextureSlot -> TextureSlot -> TextureSlot -> FragmentShader
comparison a b c d = FragmentShader $
  let depth t = S.x (SampleAt t InterpolatedUV)
      same x y = S.choose (Compare EqualF x y) 1 0
      unchanged t =
        let diff = SampleAt t InterpolatedUV - S.v4 0 1 0 1
        in same (S.dot diff diff) 0
  in S.v4 (same (depth a) (depth b)) (depth b) (unchanged c) (1-unchanged d)

frame :: [WorldDraw] -> Frame
frame ds = Frame (Color 0 1 0 1) ds []

verify :: Compositor -> Comparison -> String -> Bool -> [WorldDraw] -> IO ()
verify c compareDepth name writes ds = do
  let size = (247,139)
      casters = mapMaybe shadowCaster ds
      colour = Layer Original RGBA8 Full (pure (frame ds))
      depth = Layer Shadow RGBA8 Full (pure (frame casters))
      finish = screen compareDepth size <$>
        ((,,,) <$> depthOf Original <*> depthOf Shadow <*> colorOf Shadow <*> colorOf Original)
  check (name ++ " mode") (any worldWritesDepth ds == writes)
  check (name ++ " count") (length casters == length (filter worldWritesDepth ds))
  check (name ++ " replay") (all worldWritesDepth casters)
  forM_ [[colour,depth],[depth,colour]] $ \layers -> do
    FramePixels w h rgba <- photograph c size (Picture layers finish)
    let offsets = [0,4 .. 4*w*h-4]
        good i = BS.index rgba i == 255 && BS.index rgba (i+2) == 255
    check (name ++ " depth or colour mismatch") (all good offsets)
    check (name ++ " no witness") (any (\i -> BS.index rgba (i+1) < 255) offsets == writes)
    check (name ++ " original lost colour") (not writes || any (\i -> BS.index rgba (i+3) == 255) offsets)
  putStrLn ("passed " ++ name)

-- Uniform offset plus a texture cutout, with an explicit depth that differs
-- from the raster depth. A plain mesh substitution cannot replay this.
leaf :: Bindings p UniformSlot -> (p -> Texture) -> Bindings p (VertexShader,FragmentShader)
leaf offset texture = make <$> offset <*> sampler texture
  where
    make slot alpha =
      let displaced = VertexPosition + S.xyz (Uniform slot)
          vertex = VertexShader (Transform (Homogeneous displaced)) VertexUV VertexColor
          discard = Compare Less (S.x (SampleAt alpha InterpolatedUV)) 0.5
          z = S.w (Uniform slot) + 0.11*S.y InterpolatedUV
      in (vertex,MaskedDepthFragmentShader discard z colourField)

instanceVertex :: VertexShader
instanceVertex =
  let p = S.scale (S.w InstanceRoot) VertexPosition + S.xyz InstanceRoot
  in VertexShader (Transform (Homogeneous p)) (S.xy VertexPosition) InstanceColor

fieldVertex :: VertexShader
fieldVertex =
  let i = UnsignedFloat InstanceIndex
      p = S.scale 0.18 VertexPosition + S.v3 (0.41*i-0.62) 0 0.26
  in VertexShader (Transform (Homogeneous p)) VertexUV VertexColor

-- A deliberately colour-heavy procedural surface. A benchmark of this
-- fixture cannot predict the benefit for simpler materials.
colourField :: S.F l Vec4
colourField =
  let p = S.xy FragmentCoordinates
      grain k = S.noise2 (S.scale k p)
      value = 0.45*grain 0.007 + 0.3*grain 0.025 + 0.17*grain 0.08 + 0.08*grain 0.3
  in S.v4 value (value*value) (0.95-value) 0.58

main :: IO ()
main = do
  args <- getArgs
  check "Usage: shadow-check [--bench]" (null args || args == ["--bench"])
  let quad = [(-1,-1),(1,-1),(1,1),(-1,1)]
      vertices = [Vertex x y 0.52 ((x+1)/2) ((y+1)/2) (Color 1 0 0 1) | (x,y) <- quad]
      corners = [Vec3 x y 0 | (x,y) <- [(-1,-1),(1,-1),(1,1),(-1,-1),(1,1),(-1,1)]]
      inputs = ShaderInputs [] []
      at = identityMat4
      point i = InstanceData (Vec4 (fromIntegral i*0.42-0.61) 0 0.31 0.13)
                 (Vec4 0 0 0 0) (255,23,12,255) 0
      points = map point [0..3 :: Int]
      comp = comparison <$> sampler (\(a,_,_,_) -> a) <*> sampler (\(_,b,_,_) -> b)
                        <*> sampler (\(_,_,d,_) -> d) <*> sampler (\(_,_,_,e) -> e)
      split = Compare Less (S.x InterpolatedUV) 0.25
  meshData' <- checked (meshData vertices [0,1,2,0,2,3])
  four <- checked (instanceCount 4)
  zero <- checked (instanceCount 0)
  withOffscreenRenderer $ \r ->
    let material mode vertex fragment = bracket
          (createMaterial r (MaterialConfig mode vertex fragment)) (destroyMaterial r)
        surface mode = material mode defaultVertexShader (FragmentShader colourField)
        particles mode = material mode instanceVertex (FragmentShader colourField)
        texture = createTextureRGBA8With r Nearest 2 1 (BS.pack [255,0,0,255,0,0,0,255])
    in withCompositor r $ \c ->
       withScreen r comp $ \compareDepth ->
       bracket (createMesh r meshData') (destroyMesh r) $ \mesh ->
       bracket (createInstanceTemplate r corners) (destroyInstanceTemplate r) $ \template ->
       bracket (createInstances r points) (destroyInstances r) $ \records ->
       bracket texture (destroyTexture r) $ \mask ->
       surface WorldDepth $ \solid ->
       surface WorldAlpha $ \alpha ->
       surface WorldAdditive $ \add ->
       material WorldDepth fieldVertex (FragmentShader colourField) $ \field ->
       material WorldDepth defaultVertexShader (MaskedFragmentShader split colourField) $ \cutout ->
       material WorldDepth defaultVertexShader (DepthFragmentShader 0.18 colourField) $ \explicit ->
       particles WorldDepth $ \grass ->
       particles WorldAdditive $ \sparks ->
       P.withProgram r WorldDepthLessOrEqual (leaf (parameter fst) snd) $ \foliage -> do
         putStrLn (rendererAdapterName r)
         let draw p = WorldDrawWith mesh p inputs at
             simple = WorldDraw mesh (Just mask) at
             leaves = P.programDraw foliage mesh at (Vec4 0.13 0.06 0 0.12,mask)
             stream p xs = WorldStream template xs p inputs at
             generated n = WorldGenerate template n point grass inputs at
             repeated = WorldField mesh four field inputs at
             test = verify c compareDepth
         test "built-in" True [simple]
         test "built-in group" True [WorldMeshes (mesh :| [mesh]) Nothing at]
         test "mesh group" True [WorldMeshesWith (mesh :| [mesh]) solid inputs at]
         test "textured discard and explicit depth" True [leaves]
         test "discard" True [draw cutout]
         test "explicit depth" True [draw explicit]
         test "resident instances" True [WorldInstances template records grass inputs at]
         test "frame instances" True [stream grass points]
         test "generated instances" True [generated 4]
         test "field" True [repeated]
         test "blending" False [draw alpha,draw add,stream sparks points]
         test "eager blending filter" False
           [WorldGenerate template 4 point sparks inputs at,WorldField mesh four add inputs at]
         test "empty draws" False [stream grass [],generated 0,WorldField mesh zero field inputs at]
         test "interleaved" True [draw solid,draw add,stream grass points,leaves,draw alpha,repeated]
         test "reverse interleave" True [repeated,leaves,stream grass points,draw solid]
         checkRetirement r c compareDepth mesh inputs
         unless (null args) $ do
           let mote i = InstanceData (Vec4 (coord (mod i 64)) (coord (quot i 64)) 0.025 0.016)
                          (Vec4 0 0 0 0) (255,255,255,255) 0
               coord i = (fromIntegral i+0.5)/32-1
               clouds = stream sparks (map mote [0..4095 :: Int])
               mist = WorldDrawWith mesh alpha inputs (translateMat4 (Vec3 0 0 (-0.49)))
               mixed = [draw solid,draw explicit,leaves,mist,clouds]
               tile x y = multiplyMat4 (translateMat4 (Vec3 (centre x) (centre y) 0))
                                         (scaleMat4 (Vec3 (1/20) (1/20) 1))
               centre i = (i+0.5)/10-1
               tiles = [WorldDraw mesh Nothing (tile x y) | x <- [0..19], y <- [0..19]]
           test "benchmark" True mixed
           test "tiled terrain" True tiles
           putStrLn "Four noise octaves, cutout, blended veil and 4096 additive quads"
           benchmark c mixed
           putStrLn "400 individual built-in opaque draws"
           benchmark c tiles

checkRetirement :: Renderer -> Compositor -> Comparison -> Mesh -> ShaderInputs -> IO ()
checkRetirement r c compareDepth mesh inputs = bracket acquire (destroyMaterial r) $ \program -> do
  let original = WorldDrawWith mesh program inputs identityMat4
      size = (32,32)
  caster <- case shadowCaster original of
    Just draw@(WorldDrawWith _ borrowed _ _) -> do
      withOffscreenRenderer $ \other -> do
        result <- try (destroyMaterial other borrowed)
        case result of
          Left ForeignResource -> pure ()
          _ -> fail "borrowed material accepted a foreign renderer"
      destroyMaterial r borrowed
      pure draw
    _ -> fail "missing caster"
  let layers = [Layer Original RGBA8 Full (pure (frame [original])),
                Layer Shadow RGBA8 Full (pure (frame [caster]))]
      finish = screen compareDepth size <$>
        ((,,,) <$> depthOf Original <*> depthOf Shadow <*> colorOf Shadow <*> colorOf Original)
  ticket <- submitPhotograph c size (Picture layers finish)
  destroyMaterial r program
  FramePixels w h rgba <- awaitReadback r ticket
  let centre = 4 * (w * (h `div` 2) + w `div` 2)
  case BS.unpack (BS.take 4 (BS.drop centre rgba)) of
    [255,z,255,255] | z < 255 -> pure ()
    _ -> fail "submitted shadow failed after material release"
  let shot = Picture [] (pure (frame [caster])) :: Picture Key
  result <- try (rehearse c size shot)
  case result of
    Left ResourceReleased -> putStrLn "passed caster ownership and in-flight retirement"
    _ -> fail "caster must borrow the original resource"
  where
    acquire = createMaterial r (MaterialConfig WorldDepth defaultVertexShader defaultFragmentShader)

-- Alternate the order of the three routes to expose drift under shared load.
-- The renderer submits two identical frames per rehearsal and reports the
-- second. These are GPU timestamps, not presentation or wall-clock times.
benchmark :: Compositor -> [WorldDraw] -> IO ()
benchmark c draws = do
  let size = (1024,1024)
      run name xs = do
        let pic = Picture [] (pure (frame xs)) :: Picture Key
        report <- rehearsalReport c size pic
        case reportPasses report of
          [p] -> pure (name,p,fromIntegral (framePrepareNSec (reportMetrics report))/1e6 :: Double)
          _ -> fail "unexpected pass count"
      groups = [("full",draws),("filter",filter worldWritesDepth draws),
                ("caster",mapMaybe shadowCaster draws)]
      rendering = map (uncurry run) groups
  void (sequence rendering)
  observations <- concat <$> forM [0..44 :: Int] (\i ->
    sequence (take 3 (drop (mod i 3) (cycle rendering))))
  forM_ groups $ \(name,_) -> do
    let passes = [(p,ms) | (label,p,ms) <- observations, label == name]
        intervals = [t/1e6 | (p,_) <- passes, Just t <- [passGPUNSec p]]
        prepare = map snd passes
        summary xs =
          let sorted = sort xs
          in case (length sorted,drop 22 sorted,drop 42 sorted) of
            (45,mid:_,high:_) -> printf "%.4f/%.4f" mid high
            _ -> "unavailable"
    case passes of
      [] -> fail "missing measurement"
      (p,_):_ -> putStrLn (name ++ " calls/triangles " ++ show (passDrawCalls p,passTriangles p)
         ++ " GPU median/p95 ms " ++ summary intervals ++ " prepare median/p95 ms " ++ summary prepare)
