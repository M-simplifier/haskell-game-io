{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Lazy
import GameIO.Graphics
import qualified GameIO.Graphics.Lighting as L
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import System.Environment (getArgs)

main :: IO ()
main = do
  bound <- maybe (fail "Missing shader loop bound") pure (loopLimit 64)
  args <- getArgs
  case args of
    [] -> cpu bound >> gpu bound
    ["--cpu"] -> cpu bound
    ["--emit-shaders", directory] -> do
      let save name = BS.writeFile (directory ++ "/" ++ name) . bytes . foldMap Builder.word32LE
      save "lighting.vert.spv" (compileVertexShader defaultVertexShader)
      save "lighting.frag.spv" (compileFragmentShader (scene bound))
    _ -> fail "Usage: lighting-spec [--cpu | --emit-shaders DIR]"

bytes :: Builder.Builder -> BS.ByteString
bytes = Lazy.toStrict . Builder.toLazyByteString

up :: S.F l Vec3
up = S.v3 0 1 0

surfaceHit :: S.Geometry l
surfaceHit = S.Geometry 0 up up

cpu :: LoopLimit -> IO ()
cpu bound = do
  let black = [0,0,0]
      material = S.Surface (S.v3 0.6 0.3 0.1) 0.5 0 0
      key = S.Sun up 1
      shade light = S.reflectedLight surfaceHit material light
      direct color = (0.96 * color + 0.01 / 0.5 ** 4) / pi
      base = map direct [0.6,0.3,0.1]
      coated value = 0.96 * value + 0.01 / (pi * 0.25 ** 4)
      lit = material { S.emission = S.v3 1 2 3 }
  rgb "no artificial ambient" (S.shade surfaceHit material []) black
  rgb "emission survives no lights" (L.coatedShade surfaceHit lit 1 0.1 []) [1,2,3]
  rgb "emission is added once" (L.coatedShade surfaceHit lit 1 0.1
    [L.shadow 0 key, L.shadow (-1) (S.Ambient 9), S.PointLight up 0 2]) [1,2,3]
  rgb "normal-incidence dielectric" (shade key) base
  rgb "zero roughness uses the finite floor"
    (S.reflectedLight surfaceHit (S.Surface 0 0 0 0) (S.Sun up 0.001))
    (replicate 3 (0.00001 / (pi * 0.05 ** 4)))
  rgb "coat disabled" (L.coatedLight surfaceHit material (-1) 0 key) base
  rgb "coat saturated" (L.coatedLight surfaceHit material 2 0.25 key) (map coated base)
  rgb "conductor has no diffuse fill" (S.reflectedLight surfaceHit
    (material { S.metallic = 1 }) (S.Ambient 7)) black
  rgb "conductor tints reflection" (S.reflectedLight surfaceHit
    (material { S.metallic = 1, S.roughness = 1 }) key) (map (/ (4*pi)) [0.6,0.3,0.1])
  rgb "radius limits point source" (shade (S.PointLight up 2 2)) (map (/2) base)
  rgb "inverse-square falloff" (shade (S.PointLight (S.scale 4 up) 2 0)) (map (/8) base)
  let beam cone = shade (L.spot surfaceHit cone up 1 0)
  rgb "spot axis points away from emitter" (beam (L.Cone up 0.9 0.7)) black
  rgb "disabled spotlight" (beam (L.Cone 0 0 0)) black
  rgb "hard spot edge" (beam (L.Cone (-up) 1 1)) base
  rgb "soft spot edge" (beam (L.Cone (S.v3 3 (-4) 0) 1 0.6)) (map (/4) base)
  rgb "reversed thresholds" (beam (L.Cone (S.v3 3 (-4) 0) 0.6 1)) (map (/4) base)
  let dark :: (forall l. S.Light l) -> IO ()
      dark light = rgb "zero or opposing direction" (L.coatedLight surfaceHit material 1 0 light) black
  dark (S.Sun 0 1)
  dark (S.Sun (-up) 1)
  dark (S.PointLight 0 1 0)
  dark (L.strip surfaceHit 0 0 1 0)
  dark (L.strip surfaceHit (-up) (-2*up) 1 0)
  let darkView :: (forall l. S.Geometry l) -> IO ()
      darkView hit = rgb "zero normal or back-facing view" (L.coatedLight hit material 1 0 key) black
  darkView (S.Geometry 0 0 up)
  darkView (S.Geometry 0 up 0)
  darkView (S.Geometry 0 up (-up))
  rgb "collapsed strip" (shade (L.strip surfaceHit (2*up) (2*up) 4 0)) base
  rgb "strip parallel to reflection ray" (shade (L.strip surfaceHit up (2*up) 1 0)) (map (/2) base)
  let left = S.v3 (-1) 1 0
      right = S.v3 1 1 0
      stripPower = map (* (pi/4)) base
  rgb "strip integral" (shade (L.strip surfaceHit left right 1 0.2)) stripPower
  rgb "strip endpoint symmetry" (shade (L.strip surfaceHit right left 1 0.2)) stripPower
  rgb "zero-row table" (shade (L.pointTable Texture1 0 (UnsignedLiteral 0))) black
  rgb "out-of-range row" (shade (L.pointTable Texture1 1 (UnsignedLiteral 1))) black
  let at = L.hardShadow Texture0 0
  rgb "outside light frustum" (S.v3 (at 0) (at (S.v4 0 0 0 (-1))) (at (S.v4 2 (-0.7) 0.9 1))) [1,1,1]
  rgb "before near, past far, or beyond Y" (S.v3 (at (S.v4 0 0 (-1) 1))
    (at (S.v4 0 0 2 1)) (at (S.v4 0.9 (-2) 1 1))) [1,1,1]
  small <- maybe (fail "Missing small loop bound") pure (loopLimit 1)
  let source = L.pointTable Texture1 64
  rgb "shader loop bound limits the active prefix"
    (L.sumLights small (UnsignedLiteral 64) source shade - shade (source (UnsignedLiteral 0))) black
  let size = length . compileFragmentShader . scene
  unless (abs (size bound - size small) <= 16) (fail "Light count unrolled the shader")
  forM_ trials $ \trial ->
    forM_ [(0,3), (6,7), (12,3), (22,8), (29,15)] $ \(i,j) -> do
      observed <- sample (scene bound) trial i j
      compareValues ("CPU scene " ++ show (trial,i,j)) 5e-5 (reference trial i j) observed
  putStrLn ("Lighting laws and CPU probes passed. Fragment bytes " ++ show (4 * size bound))

rgb :: String -> (forall l. S.F l Vec3) -> [Double] -> IO ()
rgb label value expected = do
  observed <- sample (FragmentShader (S.rgba value 1)) (Trial 0 0 0 0 Above) 0 0
  compareValues label 2e-5 (expected ++ [1]) observed

compareValues :: String -> Double -> [Double] -> [Double] -> IO ()
compareValues label tolerance expected observed =
  unless (length observed == length expected &&
          and (zipWith (\a b -> abs (a-b) <= tolerance) expected observed)) $
    fail (label ++ " expected " ++ show expected ++ ", got " ++ show observed)

width, height :: Int
width = 32
height = 20

-- Active light count, receiver depth, bias, homogeneous W and view.
data Trial = Trial Float Float Float Float View deriving Show
data View = Above | Slant | Behind | Coincident deriving Show

uniforms :: Trial -> [Vec4]
uniforms (Trial active receiver bias clipW view) = [Vec4 active receiver bias clipW, eye]
  where
    eye = case view of
      Above -> Vec4 0 1 0 0
      Slant -> Vec4 3 4 0 0
      Behind -> Vec4 0 (-1) 0 0
      Coincident -> Vec4 0 0 0 0

trials :: [Trial]
trials =
  [ Trial 0 0.5 0 2 Above
  , Trial 1 0.5625 0 2 Above
  , Trial 17 0.5625 0.0625 2 Above
  , Trial 64 0.5 0 2 Above
  , Trial 96 0.5 0 2 Above
  , Trial 2 0.5 0 (-1) Above
  , Trial 0 0.5 0 0 Above
  , Trial 0 0.5 0 1 Slant
  , Trial 28 0.5 0 1 Slant
  , Trial 3 0.5 0 1 Behind
  , Trial 1 0.5 0 1 Coincident
  ]

scene :: LoopLimit -> FragmentShader
scene bound = FragmentShader $
  let controls = S.uniform 0
      u = S.x InterpolatedUV
      v = S.y InterpolatedUV
      px = 2*u - 1
      pz = 2*v - 1
      clip = S.scale (S.w controls) (S.v4 px pz (S.y controls) 1)
      texel = S.v2 (1/fromIntegral width) (1/fromIntegral height)
      visible = L.pcf3x3 Texture0 texel (S.z controls) clip
      hard = L.hardShadow Texture0 (S.z controls) clip
      hit = S.Geometry (S.v3 px 0 pz) up (S.xyz (S.uniform 1))
      paint = S.Surface (S.v3 0.45 0.21 0.08) 0.65 u (S.v3 0.02 0.01 0.04)
      response = L.coatedLight hit paint v 0.44
      lamps = L.sumLights bound (CountFromFloat (S.x controls)) (L.pointTable Texture1 64) response
      band = L.strip hit (S.v3 (-0.75) 1.25 0.5) (S.v3 0.75 1.25 0.5) (S.v3 1.1 0.5 0.15) 0.1
      beam = L.spot hit (L.Cone (-up) 0.96 0.72) up 0.75 0.1
      static = L.coatedShade hit paint v 0.44
        [S.Ambient 0.12, beam, L.shadow visible (S.Sun (2*up) (S.v3 0.5 0.7 1)), L.shadow hard band]
      hdr = static + lamps
  in S.rgba (hdr / (1 + hdr)) visible

-- Two RGBA32Float texels per row. Vary position, radius and all channels
-- independently so that a repeated first row or wrong column fails.
lamp :: Int -> (Color, Color)
lamp i =
  let f divisor = fromIntegral (mod (i * 13) divisor) / fromIntegral divisor
  in ( Color (2*f 37 - 1) (0.3 + f 19) (2*f 17 - 1) (0.2 + f 11)
     , Color (0.02 + 0.04*f 7) (0.01 + 0.05*f 23) (0.09 - 0.08*f 31) 0 )

lampBytes :: BS.ByteString
lampBytes = bytes $ foldMap pack [0..63]
  where
    pack i = let (Color x y z radius, Color r g b _) = lamp i
             in L.pointRow (Vec3 x y z) (Vec3 r g b) radius

-- Non-symmetric rectangles touch the texture boundaries and overlap.
-- One of them is coplanar with a receiver to distinguish < from <=.
blocks :: [(Int,Int,Int,Int,Float)]
blocks = [(0,3,12,13,0.25), (9,8,26,17,0.5), (27,0,32,7,0.75)]

depthAt :: Int -> Int -> Float
depthAt i j = foldr min 1 [depth | (l,t,r,b,depth) <- blocks,
                           l <= i, i < r, t <= j, j < b]

sample :: FragmentShader -> Trial -> Int -> Int -> IO [Double]
sample shader trial i j =
  case evaluateFragment shader lookupTexel parameter quad of
    Just (Color r g b a) -> pure (map realToFrac [r,g,b,a])
    Nothing -> fail "Unexpected lighting discard"
  where
    parameter slot = maybe (Vec4 0 0 0 0) id
      (lookup (Just slot) (zip (map uniformSlot [0,1]) (uniforms trial)))
    index size q = max 0 (min (size - 1) (floor (fromIntegral size * q)))
    lookupTexel Texture0 (Vec2 u v) = Color (depthAt (index width u) (index height v)) 0 0 1
    lookupTexel Texture1 (Vec2 u v) = (if u < 0.5 then fst else snd) (lamp (index 64 v))
    lookupTexel _ _ = Color 0 0 0 0
    quad = FragmentQuad (lane i j) (lane (i+1) j) (lane i (j+1)) (lane (i+1) (j+1))
    lane col row =
      let cx = fromIntegral col + 0.5
          cy = fromIntegral row + 0.5
          p = Vec3 0 0 0
          n = Vec3 0 1 0
      in FragmentSample (Vec2 (cx/fromIntegral width) (cy/fromIntegral height)) (Color 1 1 1 1)
        p n p n (Vec2 0 0) (Vec4 cx cy 0.5 1) True

-- Independent Double reference. Reconstruct the half angles from the
-- view/light cosine and Smith masking from the two slope functions.
-- Use midpoint quadrature for falloff and pixel rectangles for shadows.
reference :: Trial -> Int -> Int -> [Double]
reference (Trial active receiver bias clipW view) i j =
  [channel 0.45 0.02 0.5 1.1 red, channel 0.21 0.01 0.7 0.5 green,
   channel 0.08 0.04 1 0.15 blue, visibility]
  where
    red (Color r _ _ _) = r
    green (Color _ g _ _) = g
    blue (Color _ _ b _) = b
    u = (fromIntegral i + 0.5) / fromIntegral width
    v = (fromIntegral j + 0.5) / fromIntegral height
    px = 2*u - 1
    pz = 2*v - 1
    bounded n k = max 0 (min (n-1) k)
    visible x y = clipW <= 0 || depthAt (bounded width x) (bounded height y) + bias >= receiver
    visibility = fromIntegral (length [() | x <- [i-1..i+1], y <- [j-1..j+1], visible x y]) / 9
    sq a = a*a
    (vx,nv) = case view of
      Above -> (0,1)
      Slant -> (0.6,0.8)
      Behind -> (0,0)
      Coincident -> (0,0)
    stripDistance2 x = sq (x-px) + sq 1.25 + sq (0.5-pz)
    -- At the height of this horizontal strip the mirror ray intersects
    -- the plane y=1.25 at x=px-1.25*vx/nv. Its z is constant.
    stripX = max (-0.75) (min 0.75 (px - if nv > 0 then 1.25*vx/nv else 0))
    stripDistance = sqrt (stripDistance2 stripX)
    stripPower = sum [recip (stripDistance2 (1.5 * (fromIntegral k+0.5)/128 - 0.75))
                      | k <- [0..127 :: Int]] / 128
    beamCos = recip (sqrt (sq px + 1 + sq pz))
    beamPower = 0.75 * sq beamCos * sq (max 0 (min 1 ((beamCos - 0.72) / 0.24)))
    channel color glow key band component =
      let diffuse = color * (1-u) / pi
          f0 = 0.04 * (1-u) + color*u
          response mu lx
            | nv <= 0 = 0
            | otherwise =
                let vh2 = (1 + vx*lx + nv*mu) / 2
                    nh2 = sq (nv+mu) / (4*vh2)
                    fresnel start = start + (1-start) * (1-sqrt vh2) ** 5
                    spec rough =
                      let a2 = rough ** 4
                          d = a2 / (pi * sq (1 + nh2*(a2-1)))
                          lambda cosine = (sqrt (1 + a2*(recip (sq cosine)-1)) - 1) / 2
                          g = recip (1 + lambda nv + lambda mu)
                      in g*d/(4*nv)
                    base = mu*diffuse*(1-fresnel f0) + spec 0.65 * fresnel f0
                    coat = v*fresnel 0.04
                in base*(1-coat) + coat*spec 0.44
          point k =
            let (Color x y z radius, intensity) = lamp k
                distance2 = sq (realToFrac x-px) + sq (realToFrac y) + sq (realToFrac z-pz)
                power = realToFrac (component intensity) / max distance2 (sq (realToFrac radius))
            in power * response (realToFrac y / sqrt distance2) ((realToFrac x-px) / sqrt distance2)
          ambient = diffuse*0.12*(1-v*(0.04 + 0.96*(1-nv) ** 5))
          stripResponse = response (1.25/stripDistance) ((stripX-px)/stripDistance)
          hdr = glow + ambient + key*response 1 0*visibility
              + beamPower*response beamCos (-px*beamCos)
              + (if visible i j then band*stripPower*stripResponse else 0)
              + sum [point k | k <- [0 .. min 64 (floor active) - 1]]
      in hdr/(1+hdr)

gpu :: LoopLimit -> IO ()
gpu bound = withOffscreenRenderer $ \renderer -> do
  putStrLn ("Adapter " ++ rendererAdapterName renderer)
  let target = bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer)
      lightTable = bracket (createTextureFloat32 renderer Nearest RGBA32Float 2 64 lampBytes)
                           (destroyTexture renderer)
      material = bracket (createMaterial renderer (MaterialConfig WorldDepth defaultVertexShader (scene bound)))
                         (destroyMaterial renderer)
      mesh rectangles = bracket (either (fail . show) (createMesh renderer) (quads rectangles))
                                (destroyMesh renderer)
  target $ \depth -> target $ \color -> lightTable $ \table -> material $ \shader ->
    mesh blocks $ \blockers -> mesh [(0,0,width,height,0.5)] $ \screen ->
      forM_ trials $ \trial -> do
        let inputs = ShaderInputs [(Texture0,renderTargetDepth depth), (Texture1,table)] (uniforms trial)
            draw = WorldDrawWith screen shader inputs identityMat4
            pass output subject = RenderPass output (Frame (Color 0 0 0 1) [subject] [])
        pixels <- renderOffscreenReadback renderer
          [pass depth (WorldDraw blockers Nothing identityMat4), pass color draw] color
        let raw = pixelRGBA8 pixels
        unless (pixelWidth pixels == width && pixelHeight pixels == height &&
                BS.length raw == width*height*4) (fail "Invalid lighting readback extent")
        forM_ [(i,j) | j <- [0..height-1], i <- [0..width-1]] $ \(i,j) -> do
          let expected = map (fromIntegral . (round :: Double -> Int) . (*255)) (reference trial i j)
              actual = map fromIntegral (BS.unpack (BS.take 4 (BS.drop (4*(j*width+i)) raw)))
          compareValues ("GPU " ++ show (trial,i,j)) 1 expected actual
        putStrLn ("Matched " ++ show (width*height) ++ " pixels for " ++ show trial)

quads :: [(Int,Int,Int,Int,Float)] -> Either PlanError MeshData
quads rectangles = meshData (concatMap corners rectangles) (concatMap indices numbered)
  where
    numbered = zip [0,4..] rectangles
    indices (n,_) = map (+ n) [0,1,2,0,2,3]
    corners (left,top,right,bottom,depth) =
      let corner i j =
            let u = fromIntegral i / fromIntegral width
                v = fromIntegral j / fromIntegral height
            in Vertex (2*u - 1) (2*v - 1) depth u v (Color 1 1 1 1)
      in [corner left top, corner right top, corner right bottom, corner left bottom]
