{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word32LE)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isNothing)
import Data.Word (Word8, Word32)
import GameIO.Graphics
import GameIO.Graphics.Atmosphere
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Image (encodePng, rgbaImage)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> cpuLaws >> gpuChecks Nothing
    ["--laws"] -> cpuLaws
    ["--capture", prefix] -> cpuLaws >> gpuChecks (Just prefix)
    ["--emit-spirv", prefix] -> do
      shaft <- withSteps 48
      cloud <- withSteps 24
      forM_ [("height", heightShader), ("aerial", airShader),
             ("shafts", shaftShader shaft), ("clouds", cloudShader cloud)] $ \(name, shader) ->
        BL.writeFile (prefix ++ "-" ++ name ++ ".spv")
          (toLazyByteString (foldMap word32LE (compileFragmentShader shader)))
    _ -> fail "Usage: atmosphere-check [--laws | --capture PATH_PREFIX | --emit-spirv PATH_PREFIX]"

cpuLaws :: IO ()
cpuLaws = do
  checkFog
  checkAir
  checkSpot
  checkMarch
  checkCloud
  putStrLn "Checked analytic fog and air columns, spotlight phase, volume convergence, and cloud motion."

type Point = (Double, Double, Double)

literal :: Double -> S.Scalar l s
literal = FloatLiteral . realToFrac

point :: Point -> Expr l s Vec3
point (x,y,z) = S.v3 (literal x) (literal y) (literal z)

clear :: Vec4
clear = Vec4 0 0 0 0

observe :: FragmentShader -> Vec4 -> Vec2 -> IO [Double]
observe shader controls uv = case evaluateFragment shader texture (const controls) quad of
  Just (Color r g b a) -> pure (map realToFrac [r,g,b,a])
  Nothing -> fail "Atmosphere probe discarded its fragment"
  where
    texture _ _ = Color 1 1 1 1
    lane = FragmentSample uv (Color 1 1 1 1) (Vec3 0 0 0) (Vec3 0 0 1)
      (Vec3 0 0 0) (Vec3 0 0 1) (Vec2 0 0) (Vec4 0 0 0 1) True
    quad = FragmentQuad lane lane lane lane

evaluate :: (forall l. S.F l Vec4) -> IO [Double]
evaluate expression = observe (FragmentShader expression) clear (Vec2 0 0)

probe :: S.Transfer l s -> Expr l s Vec3 -> Expr l s Vec4
probe transfer background =
  S.rgba (S.through transfer background) (S.x (S.transmitted transfer))

checkFog :: IO ()
checkFog = do
  let paths =
        [ ("below", (0,-2,0), (4,-1,5), 0.3)
        , ("upward", (-1,-3,2), (2,9,-7), 0.4)
        , ("downward", (2,9,-7), (-1,-3,2), 0.4)
        , ("horizontal", (0,3,0), (2,3,4), 0.2)
        , ("near-horizontal", (0,3,0), (2,3.000001,4), 0.2)
        , ("at base", (0,0.15,0), (0,0.15,4), 1.5)
        , ("steep falloff", (0,-1,0), (0,4,3), 21)
        , ("zero falloff", (0,-4,0), (3,8,4), 0)
        , ("negative falloff", (0,5,0), (0,6,1), -2)
        , ("zero length", (1,2,3), (1,2,3), 0.5)
        ]
      source = (0.2, 0.4, 0.7)
      background = (0.8, 0.3, 0.1)
  forM_ paths $ \(label, from, to, decay) ->
    forM_ [0, 0.2, 3, -0.1] $ \extinction -> do
      let reference = fogColor (heightDepth extinction 0.15 decay from to) source background
          transfer = heightFog (literal extinction) 0.15 (literal decay) (point source) (point from) (point to)
      observed <- evaluate (probe transfer (point background))
      near ("height fog " ++ label ++ " at " ++ show extinction) 5e-6 reference observed
  thin <- evaluate (probe (fog 1e-9 (S.v3 1e8 2e8 3e8) 1) 0)
  near "thin fog retains in-scatter" 6e-8 [0.1,0.2,0.3,1] thin
  opaque <- evaluate (probe (fog 2 (point source) 1000) (point background))
  near "optically thick fog approaches the source" 1e-7 [0.2,0.4,0.7,0] opaque
  let a = point (0,-1,0)
      b = point (2,1,3)
      c = point (4,3,6)
      segment from to = heightFog 0.46 0.15 0.52 (point source) from to
  whole <- evaluate (probe (segment a c) (point background))
  split <- evaluate (probe (segment a b <> segment b c) (point background))
  near "collinear height fog can be split at a window" 2e-6 whole split

checkAir :: IO ()
checkAir = do
  irradiance <- evaluate (S.rgba (S.emitted (aerialPerspective (AirColumn 0 0 0.9 0.4) 4 1)) 1)
  near "air vacuum" 0 [0,0,0,1] irradiance
  forM_ [(u,v) | u <- [0,0.1,0.5,0.9,1], v <- [0,0.4,0.8,1]] $ \(u,v) -> do
    actual <- observe airShader clear (Vec2 (realToFrac u) (realToFrac v))
    near "aerial perspective transfer by wavelength" 5e-6 (airReference u v) actual
  peaks <- evaluate (S.v4 (phaseRayleigh (-1)) (phaseRayleigh 0) (phaseRayleigh 1) 1)
  near "Rayleigh angular symmetry and normalization" 1e-7 [3/(8*pi),3/(16*pi),3/(8*pi),1] peaks

checkSpot :: IO ()
checkSpot = do
  let lamp = Spotlight 0 (S.v3 0 0 5) 4 0.5 0.95 0.8
      viewForward = S.v3 0 0 (-1)
      viewBackward = S.v3 0 0 1
      onAxis = S.v3 0 0 2
      source light g ray hit = S.rgba (spotScattering light g ray hit) 1
      phase = 1 / (4*pi)
  center <- evaluate (source lamp 0 viewForward onAxis)
  near "spot center intensity divided by squared distance" 1e-7 (replicate 3 phase ++ [1]) center
  forM_ [(0,0,-2),(2,0,0),(0,0,0)] $ \hit -> do
    dark <- evaluate (source lamp 0 viewForward (point hit))
    near "spot outside the cone or at the lamp" 0 [0,0,0,1] dark
  disabled <- evaluate (source (lamp { spotDirection = 0 }) 0 viewForward onAxis)
  near "zero axis disables the spotlight" 0 [0,0,0,1] disabled
  smallAxis <- evaluate (source (lamp { spotDirection = S.v3 0 0 2e-20 }) 0 viewForward onAxis)
  near "spot axis magnitude does not alter the cone" 1e-7 center smallAxis
  clipped <- evaluate (source lamp 0 viewForward (S.v3 0 0 0.25))
  near "spot minimum attenuation radius" 3e-7 (replicate 3 (16*phase) ++ [1]) clipped
  let penumbra = S.v3 (literal (sqrt (1 - 0.875*0.875))) 0 0.875
  soft <- evaluate (source lamp 0 viewForward penumbra)
  hard <- evaluate (source (lamp { spotInnerCosine = 0.8 }) 0 viewForward penumbra)
  near "spot penumbra midpoint" 5e-7 (replicate 3 (2*phase) ++ [1]) soft
  near "spot equal cone angles" 3e-7 (replicate 3 (4*phase) ++ [1]) hard
  forward <- evaluate (source lamp 0.6 viewForward onAxis)
  backward <- evaluate (source lamp 0.6 viewBackward onAxis)
  near "spot forward phase is toward the light" 5e-6 (map (/64) (take 3 forward)) (take 3 backward)

checkMarch :: IO ()
checkMarch = do
  assert "March sample counts are bounded" (all (isNothing . marchSteps) [0,65,maxBound])
  forM_ [1,2,17,64] $ \count -> do
    steps <- withSteps count
    let solid = marchVolume steps (\_ _ -> scatteringSample 0.4 (S.v3 0.3 0.6 0.8)) 0 (S.v3 0 3 4)
    actual <- evaluate (probe solid (S.v3 0.17 0.12 0.1))
    near ("constant-medium solution, " ++ show count ++ " samples") 3e-6
      (fogColor 2 (0.3,0.6,0.8) (0.17,0.12,0.1)) actual
  steps <- withSteps 8
  let emitter = marchVolume steps (\_ _ -> VolumeSample 0 (S.v3 0.01 0.02 0.03)) 0 (S.v3 0 0 5)
      absorber = marchVolume steps (\_ _ -> VolumeSample 0.2 0) (S.v3 0 0 5) (S.v3 0 0 10)
  front <- evaluate (probe (emitter <> absorber) 0)
  back <- evaluate (probe (absorber <> emitter) 0)
  let opacity = exp (-1)
  near "pure emission in front of an absorber" 2e-7 [0.05,0.1,0.15,opacity] front
  near "absorption attenuates emission behind it" 2e-7 [0.05*opacity,0.1*opacity,0.15*opacity,opacity] back
  let overlap = marchVolume steps (\_ _ -> scatteringSample 0.2 (S.v3 0.2 0.5 0.8)
        <> VolumeSample 0.3 0) 0 (S.v3 0 0 2)
      empty = marchVolume steps (\_ _ -> VolumeSample 1 (recip 0)) 0 0
  mixed <- evaluate (probe overlap 0)
  emptyRay <- evaluate (probe empty (S.v3 0.2 0.4 0.8))
  near "overlapping media add local coefficients" 3e-7 (fogColor 1 (0.08,0.2,0.32) (0,0,0)) mixed
  near "a clipped zero-length ray cannot emit" 4e-8 [0.2,0.4,0.8,1] emptyRay
  let varied direction p = VolumeSample (0.13 + 0.04*(S.x p - 1))
        (S.scale (S.x direction) (S.v3 (0.05 + 0.02*S.x p)
          (0.1 - 0.007*S.x p) (0.02 + 0.001*S.x p*S.x p)))
      expected = map (integrate 256 0 6 . attenuate)
        [\s -> 0.07 + 0.02*s, \s -> 0.093 - 0.007*s, \s -> 0.02 + 0.001*(1+s)*(1+s)]
        ++ [exp (-1.5)]
      attenuate source s = source s * exp (-0.13*s - 0.02*s*s)
  errors <- forM [2,8,32] $ \count -> do
    k <- withSteps count
    observed <- evaluate (probe (marchVolume k varied (S.v3 1 2 3) (S.v3 7 2 3)) 0)
    pure (maxError expected observed)
  case errors of
    [coarse,medium,fine] ->
      assert ("volume midpoint convergence against independent integral " ++ show errors)
        (medium < coarse / 8 && fine < medium / 8 && fine < 5e-5)
    _ -> fail "Missing convergence observations"

checkCloud :: IO ()
checkCloud = do
  let layer coverage erosion offset = CloudLayer 2 6 2.5 coverage erosion offset
      sample :: (forall l. CloudLayer l 'FragmentStage) -> Point -> IO [Double]
      sample cloud p = evaluate (S.rgba (S.splat (cloudDensity cloud (point p))) 1)
      positions = [(x,y,z) | x <- [-3,-1.75,0,1.25,3.25], y <- [2.3,3,5.9], z <- [-3,1]]
  forM_ [1,2,6,8] $ \y -> do
    result <- sample (layer 1 0 0) (0,y,0)
    near "cloud layer has finite vertical support" 0 [0,0,0,1] result
  off <- sample (layer 0 0 0) (0,3,0)
  inverted <- sample ((layer 1 0 0) { cloudTopY = 1 }) (0,3,0)
  near "zero coverage" 0 [0,0,0,1] off
  near "inverted cloud layer" 0 [0,0,0,1] inverted
  changes <- forM positions $ \p@(x,y,z) -> do
    base <- sample (layer 0.75 0.15 0) p
    advected <- sample (layer 0.75 0.15 (S.v3 4 0 (-2))) (x+4,y,z-2)
    wetter <- sample (layer 0.95 0.15 0) p
    eroded <- sample (layer 0.75 0.8 0) p
    near "horizontal cloud advection is translation" 3e-6 base advected
    assert "cloud coverage is bounded and monotonic"
      (all (\value -> value >= 0 && value <= 1) base && and (zipWith (<=) base wetter))
    assert "edge erosion does not add cloud" (and (zipWith (>=) base eroded))
    pure (maxError wetter base, maxError eroded base)
  assert "cloud knobs change visible density"
    (any ((>0.1) . fst) changes && any ((>0.03) . snd) changes)

withSteps :: Word32 -> IO MarchSteps
withSteps count = maybe (fail ("Invalid volume sample count " ++ show count)) pure (marchSteps count)

heightDepth :: Double -> Double -> Double -> Point -> Point -> Double
heightDepth extinction base falloff from@(_,fromY,_) to@(_,toY,_) =
  max 0 extinction * distance from to * integrate 1024 0 1 density
  where density t = exp (-max 0 falloff * max 0 (fromY + t * (toY - fromY) - base))

distance :: Point -> Point -> Double
distance (x,y,z) (a,b,c) = sqrt ((x-a)*(x-a) + (y-b)*(y-b) + (z-c)*(z-c))

fogColor :: Double -> Point -> Point -> [Double]
fogColor depth (r,g,b) (x,y,z) =
  [channel r x, channel g y, channel b z, transmittance]
  where
    transmittance = exp (-depth)
    channel source background = (1 - transmittance)*source + transmittance*background

-- Composite Simpson integration evaluates the continuous equation directly.
integrate :: Int -> Double -> Double -> (Double -> Double) -> Double
integrate slices lo hi f = step / 3 * (f lo + f hi + sum
  [ (if odd i then 4 else 2) * f (lo + fromIntegral i * step) | i <- [1..slices-1] ])
  where step = (hi - lo) / fromIntegral slices

maxError :: [Double] -> [Double] -> Double
maxError expected actual = maximum (0 : zipWith (\a b -> abs (a - b)) expected actual)

near :: String -> Double -> [Double] -> [Double] -> IO ()
near label tolerance expected actual =
  assert (label ++ " expected " ++ show expected ++ ", observed " ++ show actual)
    (length expected == length actual && and (zipWith (\a b -> abs (a - b) <= tolerance) expected actual))

assert :: String -> Bool -> IO ()
assert description condition = unless condition (fail description)

heightShader :: FragmentShader
heightShader = FragmentShader (probe transfer (S.v3 0.02 0.07 0.13))
  where
    u = S.x InterpolatedUV
    v = S.y InterpolatedUV
    from = S.v3 (-0.25) (3*u - 1.5) 0
    to = S.v3 (2*u - 1) (7*v - 2.5) (0.5 + 8*u)
    transfer = heightFog 0.34 0.4 0.56 (S.v3 0.4 0.51 0.65) from to

heightReference :: Double -> Double -> [Double]
heightReference u v = fogColor
  (heightDepth 0.34 0.4 0.56 (-0.25,3*u-1.5,0) (2*u-1,7*v-2.5,0.5+8*u))
  (0.4,0.51,0.65) (0.02,0.07,0.13)

airShader :: FragmentShader
airShader = FragmentShader (probe transfer (S.v3 0.46 0.43 0.31))
  where
    u = S.x InterpolatedUV
    v = S.y InterpolatedUV
    column = AirColumn (S.scale u (S.v3 0.06 0.2 0.48)) (0.38*v) 0.74 0.55
    transfer = aerialPerspective column (S.v3 2.8 2.1 1.3) (2*u - 1)

airReference :: Double -> Double -> [Double]
airReference u v =
  [channel 0.06 2.8 0.46, channel 0.2 2.1 0.43, channel 0.48 1.3 0.31, exp (-(0.06*u + aerosol))]
  where
    c = 2*u - 1
    aerosol = 0.38*v
    channel molecule incident background =
      let depth = molecule*u + aerosol
          source = incident * (molecule*u * 3*(1+c*c)/(16*pi) + 0.74*aerosol * hg 0.55 c)
      in background * exp (-depth) + integrate 48 0 1 (\t -> source * exp (-t*depth))

hg :: Double -> Double -> Double
hg g c = (1 - g*g) / (4*pi * ((1-g)*(1-g) + 2*g*(1-c)) ** 1.5)

shaftShader :: MarchSteps -> FragmentShader
shaftShader steps = FragmentShader (probe transfer (S.v3 0.018 0.023 0.039))
  where
    u = S.x InterpolatedUV
    v = S.y InterpolatedUV
    eye = S.v3 0 0.35 0
    slope = S.v3 (0.92*(2*u-1)) (0.54*(2*v-1)) 1
    limit = S.choose (Compare Less v 0.22) 2.1 8.2
    torch = Spotlight (S.v3 (S.x (S.uniform 0)) 0.35 6) (S.v3 0 0 (-1))
      (S.v3 3.5 2.2 1.15) 0.9 0.97 0.84
    field ray p = scatteringSample 0.16 (S.v3 0.03 0.07 0.15 + S.scale visibility (spotScattering torch 0.42 ray p))
      where visibility = 0.12 + 0.88 * S.smoothstep 0.08 0.22 (abs (S.x p + 0.25))
    transfer = marchVolume steps field eye (eye + S.scale limit slope)

shaftReference :: Double -> Double -> Double -> [Double]
shaftReference lampX u v =
  [channel 0.03 3.5 0.018, channel 0.07 2.2 0.023, channel 0.15 1.15 0.039, exp (-0.16*len)]
  where
    horizontal = 0.92*(2*u - 1)
    vertical = 0.54*(2*v - 1)
    slopeLength = sqrt (horizontal*horizontal + vertical*vertical + 1)
    len = slopeLength * if v < 0.22 then 2.1 else 8.2
    rayX = horizontal / slopeLength
    rayY = vertical / slopeLength
    rayZ = recip slopeLength
    lighting s
      | d == 0 = 0
      | otherwise = cone * hg 0.42 scatteringCosine * visibility / max 0.81 (d*d)
      where
        x = s*rayX - lampX
        y = s*rayY
        z = s*rayZ - 6
        d = sqrt (x*x + y*y + z*z)
        cone = smoothstep 0.84 0.97 (-z/d)
        scatteringCosine = -(rayX*x + rayY*y + rayZ*z)/d
        visibility = 0.12 + 0.88 * smoothstep 0.08 0.22 (abs (s*rayX + 0.25))
    shaft = integrate 512 0 len (\s -> 0.16 * lighting s * exp (-0.16*s))
    channel ambient intensity background =
      ambient + (background - ambient)*exp (-0.16*len) + intensity*shaft

smoothstep :: Double -> Double -> Double -> Double
smoothstep lo hi x = t*t*(3 - 2*t)
  where t = max 0 (min 1 ((x - lo) / (hi - lo)))

cloudShader :: MarchSteps -> FragmentShader
cloudShader steps = FragmentShader (probe transfer sky)
  where
    u = S.x InterpolatedUV
    v = S.y InterpolatedUV
    controls = S.uniform 0
    layer = CloudLayer 2.4 7 2.5 (S.y controls) 0.37 (S.v3 (S.x controls) 0 0)
    eye = S.v3 0 1.9 (-4)
    hit = S.v3 (19*(u-0.5)) (3.1 + 12.4*(0.5-v)) 18
    towardSun = S.v2 (u-0.78) (v-0.55)
    halo = 0.15 * exp (-20 * S.dot towardSun towardSun)
    sky = S.mix (S.v3 0.055 0.116 0.25) (S.v3 0.67 0.39 0.24) (v*v)
      + S.scale halo (S.v3 1 0.64 0.25)
    field _ p = scatteringSample (0.84 * cloudDensity layer p) (S.mix shadow sunshine visibility)
      where
        shadow = S.v3 0.045 0.083 0.17
        sunshine = S.v3 0.96 0.76 0.52
        ahead = cloudDensity layer (p + S.v3 (-0.9) 1.5 (-0.5))
        visibility = exp (-5*ahead)
    transfer = marchVolume steps field eye hit

gpuChecks :: Maybe FilePath -> IO ()
gpuChecks capture = withOffscreenRenderer $ \renderer -> do
  putStrLn ("Adapter " ++ rendererAdapterName renderer)
  shaft <- withSteps 48
  cloud <- withSteps 24
  meshDescription <- convert (meshData (map corner [(0,0),(1,0),(1,1),(0,1)]) [0,1,2,0,2,3])
  bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target ->
    bracket (createMesh renderer meshDescription) (destroyMesh renderer) $ \mesh -> do
      let render shader use =
            bracket (createMaterial renderer (MaterialConfig WorldDepth defaultVertexShader shader))
              (destroyMaterial renderer) use
          photo label material controls = do
            let draw = WorldDrawWith mesh material (ShaderInputs [] controls) identityMat4
                passes = [RenderPass target (Frame (Color 0 0 0 1) [draw] [])]
            pixels <- renderOffscreenReadback renderer passes target
            assert "Unexpected render target size"
              (pixelWidth pixels == width && pixelHeight pixels == height
                && BS.length (pixelRGBA8 pixels) == 4*width*height)
            forM_ capture $ \prefix -> saveCapture (prefix ++ "-" ++ label ++ ".png") pixels
            report <- rendererLastReport renderer
            let timings = [n / 1e6 | r <- maybe [] pure report,
                  pass <- reportPasses r, n <- maybe [] pure (passGPUNSec pass)]
            putStrLn (label ++ " GPU pass milliseconds " ++ show timings)
            pure pixels
      render heightShader $ \material -> do
        pixels <- photo "height" material []
        verifyImage "height fog" 1 heightReference pixels
      render airShader $ \material -> do
        pixels <- photo "aerial" material []
        verifyImage "aerial perspective" 1 airReference pixels
      render (shaftShader shaft) $ \material -> do
        left <- photo "shaft-left" material [Vec4 (-0.8) 0 0 0]
        right <- photo "shaft-right" material [Vec4 0.8 0 0 0]
        verifyImage "moving shaft, left" 2 (shaftReference (-0.8)) left
        verifyImage "moving shaft, right" 2 (shaftReference 0.8) right
        assert "moving the lamp changes the visible ray field" (visibleChanges left right > 100)
      let shader = cloudShader cloud
      render shader $ \material -> do
        first <- photo "cloud-still" material [Vec4 0 0.8 0 0]
        shifted <- photo "cloud-wind" material [Vec4 2 0.8 0 0]
        verifyCloud "still cloud" shader (Vec4 0 0.8 0 0) first
        verifyCloud "advected cloud" shader (Vec4 2 0.8 0 0) shifted
        assert "wind moves the rendered cloud silhouette" (visibleChanges first shifted > 100)
        let hasCloud = any (any (<120) . drop 3 . pixelAt first) allPixels
            hasSky = any (\p -> drop 3 (pixelAt first p) == [255]) allPixels
        assert "the frame contains both dense cloud and a clear sky ray" (hasCloud && hasSky)
  where corner (u,v) = Vertex (2*u-1) (2*v-1) 0 u v (Color 1 1 1 1)

width, height :: Int
width = 96
height = 64

allPixels :: [(Int, Int)]
allPixels = [(x,y) | y <- [0..height-1], x <- [0..width-1]]

uvAt :: (Int, Int) -> (Double, Double)
uvAt (x,y) = ((fromIntegral x + 0.5) / fromIntegral width,
             (fromIntegral y + 0.5) / fromIntegral height)

pixelAt :: FramePixels -> (Int, Int) -> [Word8]
pixelAt pixels (x,y) = BS.unpack (BS.take 4 (BS.drop (4 * (y*width + x)) (pixelRGBA8 pixels)))

colorBytes :: [Double] -> [Word8]
colorBytes = map (round . (*255) . max 0 . min 1)

byteDifference :: Word8 -> Word8 -> Int
byteDifference a b = abs (fromIntegral a - fromIntegral b)

visibleChanges :: FramePixels -> FramePixels -> Int
visibleChanges a b = length
  [p | p <- allPixels, or (zipWith (\x y -> byteDifference x y > 4)
    (take 3 (pixelAt a p)) (take 3 (pixelAt b p)))]

verifyImage :: String -> Int -> (Double -> Double -> [Double]) -> FramePixels -> IO ()
verifyImage label tolerance reference pixels = do
  errors <- forM allPixels $ \p -> do
    let (u,v) = uvAt p
    verifyPixel label tolerance p (colorBytes (reference u v)) (pixelAt pixels p)
  putStrLn (label ++ " matches the independent Double reference in " ++ show (width*height)
    ++ " pixels, maximum RGBA code error " ++ show (maximum (0:errors)))

verifyCloud :: String -> FragmentShader -> Vec4 -> FramePixels -> IO ()
verifyCloud label shader controls pixels = do
  errors <- forM [(x,y) | x <- [8,25..width-1], y <- [3,14..height-1]] $ \p -> do
    let (u,v) = uvAt p
    expected <- observe shader controls (Vec2 (realToFrac u) (realToFrac v))
    verifyPixel label 1 p (colorBytes expected) (pixelAt pixels p)
  putStrLn (label ++ " matches the shader interpreter at " ++ show (length errors)
    ++ " pixels, maximum RGBA code error " ++ show (maximum (0:errors)))

verifyPixel :: String -> Int -> (Int, Int) -> [Word8] -> [Word8] -> IO Int
verifyPixel label tolerance position expected observed = do
  let errorValue = maximum (0 : zipWith byteDifference expected observed)
  assert (label ++ " " ++ show position ++ " expected " ++ show expected ++ ", observed " ++ show observed)
    (length observed == 4 && errorValue <= tolerance)
  pure errorValue

saveCapture :: FilePath -> FramePixels -> IO ()
saveCapture path pixels = do
  let display = BS.pack
        [if i `rem` 4 == 3 then 255 else srgb channel | (i,channel) <- zip [0 :: Int ..] (BS.unpack (pixelRGBA8 pixels))]
      srgb channel = round (255 * encoded)
        where
          linear = fromIntegral channel / 255 :: Double
          encoded
            | linear <= 0.0031308 = 12.92 * linear
            | otherwise = 1.055 * linear ** (1/2.4) - 0.055
  image <- convert (rgbaImage width height display)
  BS.writeFile path (encodePng image)

convert :: Show e => Either e a -> IO a
convert = either (fail . show) pure
