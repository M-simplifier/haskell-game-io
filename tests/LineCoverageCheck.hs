-- Sweep a stationary scene across one pixel by rotating the camera. Measure
-- against the projected trapezoid clipped to each pixel on the CPU.
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (toLazyByteString, word32LE)
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import Data.List qualified as List
import Data.Maybe (isNothing, listToMaybe)
import qualified GameIO.Graphics as G
import GameIO.Graphics.LineCoverage
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import GameIO.Image (rgbaImage, encodePng)
import System.Environment (getArgs)
import System.FilePath ((</>))
import Text.Printf (printf)

size :: (Int,Int)
size = (640,360)

fov, focal :: Float
fov = 1
focal = fromIntegral (snd size) / (2*tan (fov/2))

near, far :: Float
near = 0.066
far = 850

type Shot = [G.RenderPass]

data Methods = Methods
  { point :: G.Mat4 -> G.Mesh -> Shot
  , area :: G.Mat4 -> G.Mesh -> Shot
  , super :: G.Mat4 -> G.Mesh -> Shot
  , capture :: Shot -> IO G.FramePixels
  , occluded :: G.Mat4 -> G.Mesh -> G.Mesh -> Shot
  }

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runDemo Nothing False
    ["--bench"] -> runDemo Nothing True
    ["--capture",path] -> runDemo (Just path) False
    ["--emit-spirv",dir] -> emitSpirv dir
    _ -> fail "Usage: line-coverage-check [--bench | --capture PATH.png | --emit-spirv DIRECTORY]"

emitSpirv :: FilePath -> IO ()
emitSpirv output =
  forM_ configurations $ \(name,G.MaterialConfig _ vertex fragment) -> do
    write (name ++ ".vert.spv") (compileVertexShader vertex)
    write (name ++ ".frag.spv") (compileFragmentShader fragment)
  where
    configurations =
      [ ("centre",lineMaterial CentreSample), ("coverage",lineMaterial AreaCoverage)
      , ("relative",lineMaterialWithProjection relativeProject AreaCoverage) ]
    write path words32 = BL.writeFile (output </> path) (toLazyByteString (foldMap word32LE words32))

runDemo :: Maybe FilePath -> Bool -> IO ()
runDemo output measure = do
  projection <- either (fail . show) pure (G.perspectiveMat4 fov (fromIntegral (fst size)/fromIntegral (snd size)) near far)
  G.withOffscreenRenderer $ \r -> do
    putStrLn ("Adapter: " ++ G.rendererAdapterName r)
    withMethods r size $ \methods -> do
      let line = Line (G.Vec3 0 (-1) (-5)) (G.Vec3 0 1 (-5)) 0.004 (G.Color 1 0 0 1)
      withMesh r [line] $ \axis -> do
        calibration methods projection line axis
        withBlocker r 4 $ \blocker -> do
          hidden <- capture methods (occluded methods projection axis blocker)
          let center = redAt hidden 320 180
              above = redAt hidden 320 137
          unless (center == 0 && above > 0.1) (fail "Depth occlusion changed")
          putStrLn "D32 occlusion: hidden behind blocker, visible above it."
      let tilt = Line (G.Vec3 (-0.43) (-0.9) (-4.7)) (G.Vec3 0.43 0.9 (-5.4)) 0.004 (G.Color 1 0 0 1)
      withMesh r [tilt] (diagonal methods projection tilt)
      clipCheck r methods projection
      hdrCheck r projection
      crossingCheck r projection
      forM_ output $ \path -> withMesh r instrument $ \mesh -> do
        let view = moveCamera projection 0.013
        photos <- mapM (\method -> capture methods (method methods view mesh)) [point,area,super]
        saveSheet path photos
    when measure $ withMethods r (1600,900) $ \methods ->
      withMesh r loadScene (benchmark r methods projection)

withMesh :: G.Renderer -> [Line] -> (G.Mesh -> IO a) -> IO a
withMesh r segments use = do
  geometry <- either (fail . show) pure (lineMesh segments)
  bracket (G.createMesh r geometry) (G.destroyMesh r) use

withBlocker :: G.Renderer -> Float -> (G.Mesh -> IO a) -> IO a
withBlocker r distance use = do
  let square = [G.Vertex x y (-distance) 0 0 (G.Color 0 0 0 1) | (x,y) <- [(-0.3,-0.3),(0.3,-0.3),(0.3,0.3),(-0.3,0.3)]]
  geometry <- either (fail . show) pure (G.meshData square [0,1,2,0,2,3])
  bracket (G.createMesh r geometry) (G.destroyMesh r) use

-- The line recedes from 3 to 6 metres over twelve screen rows. The centres
-- of rows 174 and 175 are at depths 3.064 and 3.2. Stretching a single quad
-- for end coverage would push both behind the plane at 3.09.
crossingCheck :: G.Renderer -> G.Mat4 -> IO ()
crossingCheck r projection = do
  let start = G.Vec3 0 (18/focal) (-3)
      end = G.Vec3 0 (-36/focal) (-6)
      segment d = Line start end d (G.Color 1 0 0 1)
  invalid <- withLines r [segment 0] (const (fail "accepted zero diameter" :: IO ()))
  unless (invalid == Left (G.InvalidVertex 0)) (fail "invalid diameter")
  result <- withLines r [segment 0.005] $ \batch -> do
    let draw = drawLines batch
    unless (isNothing (draw (0,360) fov projection) && isNothing (draw size (0/0) projection))
      (fail "invalid camera")
    strand <- maybe (fail "missing line batch") pure (draw size fov projection)
    unless (isNothing (G.shadowCaster strand)) (fail "emission cast a shadow")
    withBlocker r 3.09 $ \blocker -> target r G.RGBA8 size $ \output -> do
      let frame = G.Frame (G.Color 0 0 0 1) [G.WorldDraw blocker Nothing projection,strand] []
      pixels <- G.renderOffscreenReadback r [G.RenderPass output frame] output
      unless (redAt pixels 320 174 > 0.2 && redAt pixels 320 175 == 0)
        (fail "cap filtering moved the depth crossing")
  either (fail . show) pure result
  putStrLn "Endpoint coverage preserves the line's depth crossing."

target :: G.Renderer -> G.TargetFormat -> (Int,Int) -> (G.RenderTarget -> IO a) -> IO a
target r format (w,h) = bracket (G.createRenderTarget r format w h) (G.destroyRenderTarget r)

withMethods :: G.Renderer -> (Int,Int) -> (Methods -> IO a) -> IO a
withMethods r extent@(w,h) use =
  target r G.RGBA8 extent $ \output ->
  target r G.RGBA16Float extent $ \native ->
  target r G.RGBA16Float doubled $ \big ->
  bracket (G.createMaterial r (lineMaterial CentreSample)) (G.destroyMaterial r) $ \raw ->
  bracket (G.createMaterial r (lineMaterial AreaCoverage)) (G.destroyMaterial r) $ \covered ->
  withScreen r ((\slot -> FragmentShader (SampleAt slot InterpolatedUV)) <$> sampler id) $ \copy ->
  withScreen r (downsample <$> sampler id) $ \resolve ->
    let world out dimensions material vp mesh opaque =
          let linesToDraw = maybe [] pure (lineDraw dimensions fov vp [] mesh material)
          in G.RenderPass out (G.Frame (G.Color 0 0 0 1) (opaque ++ linesToDraw) [])
        finish effect source = G.RenderPass output (screen effect extent (G.renderTargetTexture source))
        single material vp mesh opaque = [world native extent material vp mesh opaque, finish copy native]
    in use Methods
         { point = \vp mesh -> single raw vp mesh [], area = \vp mesh -> single covered vp mesh []
         , super = \vp mesh -> [world big doubled raw vp mesh [], finish resolve big]
         , capture = \passes -> G.renderOffscreenReadback r passes output
         , occluded = \vp mesh blocker -> single covered vp mesh [G.WorldDraw blocker Nothing vp]
         }
  where
    doubled = (2*w,2*h)
    downsample slot = FragmentShader $
      let tap x y = SampleAt slot (InterpolatedUV + S.v2 x y)
          dx = FloatLiteral (0.25 / fromIntegral w)
          dy = FloatLiteral (0.25 / fromIntegral h)
      in S.rgba (S.xyz (S.scale 0.25 (tap dx dy + tap (-dx) dy + tap dx (-dy) + tap (-dx) (-dy)))) 1

moveCamera :: G.Mat4 -> Float -> G.Mat4
moveCamera projection yaw = G.multiplyMat4 projection (G.rotateYMat4 yaw)

redAt :: G.FramePixels -> Int -> Int -> Double
redAt frame x y = fromIntegral (BS.index (G.pixelRGBA8 frame) (4*(y*fst size+x))) / 255

shifts :: [Float]
shifts = [atan ((fromIntegral tick / 48 - 0.5) / focal) | tick <- [0::Int ..47]]

calibration :: Methods -> G.Mat4 -> Line -> G.Mesh -> IO ()
calibration methods projection line mesh = do
  observed <- forM [("centre",point),("box coverage",area),("2x2 SSAA",super)] $ \(name,method) -> do
    rows <- forM shifts $ \yaw -> do
      let view = moveCamera projection yaw
      image <- capture methods (method methods view mesh)
      let row = [314..326]
          energy = sum [redAt image x 180 | x <- row]
          expected = sum [pixelCoverage line view x 180 | x <- row]
      pure (energy, abs (energy-expected))
    let energies = map fst rows
        maxError = maximum (map snd rows)
    printf "%s (axis): dark %d/%d, linear row energy %.4f..%.4f, max abs error %.4f\n"
      name (length (filter (==0) energies)) (length energies) (minimum energies) (maximum energies) maxError
    pure (minimum energies, maxError)
  unless (case observed of
      [(raw,errRaw),(covered,err),(_,err2x)] -> raw==0 && covered>0.24 && err<0.009 && err<min errRaw err2x
      _ -> False) (fail "Area coverage calibration changed")

diagonal :: Methods -> G.Mat4 -> Line -> G.Mesh -> IO ()
diagonal methods projection line mesh = do
  let window = [(x,y) | x <- [314..326], y <- [174..186]]
      check method yaw = do
        let view = moveCamera projection yaw
        frame <- capture methods (method methods view mesh)
        pure (sum [abs (redAt frame x y - pixelCoverage line view x y) | (x,y) <- window] / fromIntegral (length window))
      mean xs = sum xs / fromIntegral (length xs)
  raw <- mean <$> mapM (check point) shifts
  aa <- mean <$> mapM (check area) shifts
  ssaa <- mean <$> mapM (check super) shifts
  printf "Tilted, depth-varying line, centre crop mean absolute error: centre %.5f / coverage %.5f / 2x2 %.5f\n" raw aa ssaa
  unless (aa < 0.004 && aa < min raw ssaa) (fail "Tilted-line coverage changed")

clipCheck :: G.Renderer -> Methods -> G.Mat4 -> IO ()
clipCheck r methods projection = do
  let white = G.Color 1 0 0 1
      front = G.Vec3 0.35 0 (-2)
      behind = G.Vec3 0 0 0.04
      run segments = withMesh r segments $ \mesh -> capture methods (area methods projection mesh)
      row image = sum [redAt image x 180 | x <- [0..(fst size-1)]]
      emptyRed image = and [redAt image x y == 0 | x<-[0..fst size-1], y<-[0..snd size-1]]
  visible <- run [Line behind front 0.001 white]
  empty <- run [Line behind (G.Vec3 1 0 0.06) 0.001 white, Line front front 0.001 white]
  unless (row visible > 1 && emptyRed empty) (fail "Eye-plane clipping changed")
  putStrLn "Clip: a segment crossing the eye plane remains visible; behind and zero-length segments vanish."

-- Exercise the custom projection and slot 1 at a large world coordinate.
-- A linear 1/8 readout keeps a super-white contribution observable as bytes.
hdrCheck :: G.Renderer -> G.Mat4 -> IO ()
hdrCheck r projection =
  target r G.RGBA16Float size $ \hdr ->
  target r G.RGBA8 size $ \output ->
  bracket (G.createMaterial r config) (G.destroyMaterial r) $ \material ->
  withScreen r (expose <$> sampler id) $ \display ->
  withMesh r [line] $ \mesh -> do
    draw <- maybe (fail "Expected a line draw") pure (lineDraw size fov projection [origin] mesh material)
    let scene = G.Frame (G.Color 0 0 0 1) [draw] []
        passes = [G.RenderPass hdr scene, G.RenderPass output (screen display size (G.renderTargetTexture hdr))]
    frame <- G.renderOffscreenReadback r passes output
    let measured = sum [redAt frame x 180 | x <- [314..326]]
        expected = realToFrac (4*focal*0.004/5)
    unless (abs (measured-expected)<0.015) (fail "HDR or relative projection changed")
    printf "Camera-relative HDR at world z=-7200 m: linear row energy %.4f, expected %.4f after exposure.\n" measured expected
  where
    origin = G.Vec4 0 0 (-7200) 0
    config = lineMaterialWithProjection relativeProject AreaCoverage
    line = Line (G.Vec3 0 (-1) (-7205)) (G.Vec3 0 1 (-7205)) 0.004 (G.Color 32 0 0 1)
    expose slot = FragmentShader (S.rgba (S.scale 0.125 (S.xyz (SampleAt slot InterpolatedUV))) 1)

relativeProject :: S.V l G.Vec3 -> S.V l G.Vec4
relativeProject p = Transform (Homogeneous (p-S.xyz (S.uniform 1)))

-- Reference area: clip the projected trapezoid to the pixel square.
type Point = (Double,Double)

pixelCoverage :: Line -> G.Mat4 -> Int -> Int -> Double
pixelCoverage (Line a b diameter _) vp ix iy =
  let (ax,ay,aw) = project a
      (bx,by,bw) = project b
      len = sqrt ((bx-ax)^ (2::Int) + (by-ay)^ (2::Int))
      nx = (ay-by)/len
      ny = (bx-ax)/len
      ra = realToFrac (focal * diameter / 2) / aw
      rb = realToFrac (focal * diameter / 2) / bw
      polygon = [(ax-ra*nx,ay-ra*ny),(ax+ra*nx,ay+ra*ny),(bx+rb*nx,by+rb*ny),(bx-rb*nx,by-rb*ny)]
      x = fromIntegral ix
      y = fromIntegral iy
      clipped = List.foldl' (flip clipPolygon) polygon
        [\p -> fst p-x, \p -> x+1-fst p, \p -> snd p-y, \p -> y+1-snd p]
  in abs (sum [lx*ry-ly*rx | ((lx,ly),(rx,ry)) <- edges clipped]) / 2
  where
    project (G.Vec3 x y z) = case G.transformVec4 vp (G.Vec4 x y z 1) of
      G.Vec4 px py _ pw ->
        ((0.5+realToFrac px/(2*wd))*fromIntegral (fst size),
         (0.5+realToFrac py/(2*wd))*fromIntegral (snd size), wd)
        where wd = realToFrac pw

edges :: [a] -> [(a,a)]
edges [] = []
edges (p:ps) = zip (p:ps) (ps ++ [p])

clipPolygon :: (Point -> Double) -> [Point] -> [Point]
clipPolygon distance polygon = concatMap segment (edges polygon)
  where
    segment (a@(ax,ay),b@(bx,by)) =
      let da = distance a
          db = distance b
          t = da/(da-db)
          boundary = (ax+(bx-ax)*t, ay+(by-ay)*t)
      in case (da>=0, db>=0) of
           (True,True) -> [b]
           (True,False) -> [boundary]
           (False,True) -> [boundary,b]
           (False,False) -> []

instrument :: [Line]
instrument = rings ++ spokes
  where
    rings = [seg layer i | layer <- [0::Int ..5], i <- [0::Int ..117]]
    seg layer i =
      let k = fromIntegral layer
          t = 2*pi*fromIntegral i/118
          r = 1.10 + 0.16*k
          at a = G.Vec3 (r*cos a) (r*sin a*(0.62+0.04*k)) (-7 + 0.71*cos (a+0.58*k))
          color = if even layer then G.Color 0.15 0.83 1.6 1 else G.Color 1.4 0.51 0.18 1
      in Line (at t) (at (t+0.050)) (0.0036+0.0014*k) color
    spokes =
      [ let a = 2*pi*fromIntegral i/61
            at d = G.Vec3 (d*cos a) (d*sin a*0.69) (-7.03 + 0.45*sin (3*a))
        in Line (at 0.43) (at 1.07) 0.003 (G.Color 0.42 1.1 0.55 1)
        | i <- [0::Int ..60]]

loadScene :: [Line]
loadScene =
  [ let x = (fromIntegral ix-17.5)*0.255
        y = (fromIntegral iy-15.5)*0.18
        z = -8.4 - 0.5*cos (x*2)/cosh y
        tint = G.Color 0.38 0.81 1.4 0.7
    in Line (G.Vec3 x y z) (G.Vec3 (x+0.12) (y+0.28) (z+0.1)) 0.007 tint
  | ix <- [0::Int ..35], iy <- [0::Int ..31]]

benchmark :: G.Renderer -> Methods -> G.Mat4 -> G.Mesh -> IO ()
benchmark r methods projection mesh = do
  let makers = [("centre",point),("box coverage",area),("2x2 SSAA",super)]
      view k = moveCamera projection (fromIntegral k/2000)
      runs k = [(name, method methods (view k) mesh) | (name,method) <- makers]
      draw (name,passes) = do
        G.renderOffscreen r passes
        sample <- G.rendererLastMetrics r
        pure (name, sample >>= G.frameGPUNSec)
  forM_ (runs (0::Int)) $ \(_,passes) -> do
    _ <- G.prewarmOffscreen r passes
    pure ()
  samples <- concat <$> mapM (\k -> mapM draw (runs k)) [1::Int ..91]
  putStrLn "Completed GPU timestamps, 1152 segments, 1600x900 output from RGBA16F, no readback."
  forM_ makers $ \(name,_) -> do
    let ms = sort [n/1e6 | (label,Just n) <- samples, label==name]
        percentile p = listToMaybe (drop (floor (p * fromIntegral (length ms - 1))) ms)
    case (percentile (0.5::Double), percentile (0.95::Double)) of
      (Just med,Just p95) -> printf "%s: median %.4f ms, p95 %.4f ms (%d)\n" name med p95 (length ms)
      _ -> putStrLn (name ++ ": no GPU timestamps")

saveSheet :: FilePath -> [G.FramePixels] -> IO ()
saveSheet path panels = do
  let (w,h) = size
      cropW = 252
      cropH = 206
      x0 = div (w-cropW) 2
      y0 = div (h-cropH) 2
      pixels = BS.concat
        [ BS.take (4*cropW) (BS.drop (4*(w*y+x0)) (G.pixelRGBA8 image))
        | y <- [y0..y0+cropH-1], image <- panels ]
      -- Apply display gamma after the comparison. Tests measure linear bytes.
      toDisplay i value
        | mod i 4 == 3 = 255
        | otherwise = round (255*((fromIntegral value/255::Double)**(1/2.2)))
      encoded = BS.pack (zipWith toDisplay [0::Int ..] (BS.unpack pixels))
  image <- either (fail . show) pure (rgbaImage (cropW*length panels) cropH encoded)
  BS.writeFile path (encodePng image)
