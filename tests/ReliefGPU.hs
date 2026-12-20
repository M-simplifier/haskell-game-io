-- Offscreen regression checks. The fixtures use real projected triangles
-- and D32 attachments. No shader evaluator supplies the expected values.
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word32LE)
import Data.ByteString.Lazy qualified as BL
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Program (compileBindings)
import GameIO.Graphics.Relief qualified as R
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Image (encodePng, rgbaImage)
import System.Directory (doesPathExist)
import System.Environment (getArgs)
import Text.Printf (printf)

main :: IO ()
main = getArgs >>= \args -> case args of
  [] -> runChecks Nothing
  ["--capture", path] -> do
    exists <- doesPathExist path
    when exists (fail ("Output already exists: " ++ path))
    runChecks (Just path)
  ["--emit-spirv", path] -> emit R.reliefBindings path
  ["--emit-tight-spirv", path] -> emit (R.reliefBindingsFor R.TightContact) path
  _ -> fail "Usage: relief-gpu [--capture PNG | --emit-spirv PATH | --emit-tight-spirv PATH]"
  where
    emit bindings path = do
      (program,_) <- checked (compileBindings bindings)
      BL.writeFile path (toLazyByteString (foldMap word32LE (compileFragmentShader program)))

runChecks :: Maybe FilePath -> IO ()
runChecks output = withOffscreenRenderer $ \r -> withCompositor r $ \c ->
  R.withRelief r $ \broad ->
  R.withReliefMode r R.TightContact $ \tight -> do
    putStrLn (rendererAdapterName r)
    forM_ [(R.BroadContact,broad),(R.TightContact,tight)] $ \(mode,fx) -> do
      forM_ [(257,129),(192,256)] $ \size -> checks r c mode fx size
      checkHDR r c fx
    forM_ [(300,180),(600,360),(1200,720)] $ \size ->
      contactChart r c broad tight size (if size == (600,360) then output else Nothing)
    putStrLn "Relief checks passed."

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

data Panel = Panel Float Float Float Float

-- Screen x bounds and the forward distances of the two ends. A single
-- sloping plane has a linear ramp in device depth, not in eye distance.
withPanel :: Renderer -> Float -> Panel -> (Mesh -> IO a) -> IO a
withPanel r aspect (Panel l h a b) use = do
  let v x y d = Vertex (x*d*aspect) (-y*d) (-d) 0 0 pigment
  patch <- checked (meshData [v l (-1) a, v h (-1) b, v h 1 b, v l 1 a] [0,1,2,0,2,3])
  bracket (createMesh r patch) (destroyMesh r) use

pigment :: Color
pigment = Color 0.25 0.375 0.5 0.625

data LayerName = Source | Surfaces | Developed deriving (Eq, Ord, Show)

-- A blue strip suspended above a flat card and a folded sheet that actually
-- touches it. Construct the triangles from projected coordinates so the
-- measurement bands stay on the card at each resolution.
contactChart :: Renderer -> Compositor -> R.Relief -> R.Relief -> (Int,Int) -> Maybe FilePath -> IO ()
contactChart r c fx local size@(w,h) output = do
  let aspect = fromIntegral w / fromIntegral h
      vertex x y d = Vertex ((2*x-1)*d*aspect) ((1-2*y)*d) (-d) 0 0
      face colour top bottom left a right b =
        [vertex left top a colour,vertex right top b colour,
         vertex right bottom b colour,vertex left bottom a colour]
      card = Color 0.92 0.87 0.78 1
      faces = [ face card 0 1 0 4 1 4
              , face (Color 0.06 0.36 0.42 1) 0.2 0.8 0.28 3.6 0.30 3.6
              , face (Color 0.99 0.58 0.23 1) 0.2 0.8 0.62 4 0.68 3.6
              , face (Color 0.76 0.27 0.13 1) 0.2 0.8 0.68 3.6 0.74 4 ]
      quad i = map (4*i +) [0,1,2,0,2,3]
      look = (R.daylight 0.1 100 (pi/2))
        { R.hazeDensity = 0, R.shaftStrength = 0, R.contactRadius = 0.78 }
  lens <- checked (perspectiveMat4 (pi/2) aspect 0.1 100)
  chart <- checked (meshData (concat faces) (concatMap quad [0..3]))
  bracket (createMesh r chart) (destroyMesh r) $ \mesh -> do
    let src = Layer Source RGBA16Float Full (pure (Frame card [WorldDraw mesh Nothing lens] []))
        draw effect settings = pixelRGBA8 <$> photograph c size
          (Picture [src] (R.relief effect size settings Source))
    let unlit = look { R.contactStrength = 0 }
    plain <- draw fx unlit
    off <- draw local unlit
    check "zero contact strength agrees across modes" (off == plain)
    let -- Mean loss of red on the card. Each band is 2% of the image width.
        loss bytes start =
          let xs = [start*w `div` 100 .. (start+2)*w `div` 100 - 1]
              offsets = [4*(y*w+x) | y <- [h `div` 3 .. 2*h `div` 3-1], x <- xs]
              value image i = fromIntegral (BS.index image i) :: Double
          in sum [value plain i - value bytes i | i <- offsets] / fromIntegral (length offsets)
        report label bytes = printf "%dx%d %s: strip %.4f, fold %.4f, flat %.4f\n"
          w h (label :: String) (loss bytes 30) (loss bytes 60) (loss bytes 45) :: IO ()
    broad <- draw fx look
    report "broad" broad
    check "near silhouette reproduced" (loss broad 30 > 4)
    check "fold casts a contact shadow" (loss broad 60 > 2)
    check "isolated card stays flat" (loss broad 45 == 0)
    tight <- draw local look
    report "tight" tight
    let leftHalf bytes = BS.concat [BS.take (2*w) (row y bytes) | y <- [0..h-1]]
        row y = BS.take (4*w) . BS.drop (y*4*w)
    check "suspended strip casts no contact shadow" (leftHalf tight == leftHalf plain)
    check "touching fold keeps a shadow" (loss tight 60 > 2)
    check "isolated card stays flat with tight contact" (loss tight 45 == 0)
    forM_ output $ \path -> do
      let pair = BS.concat [row y image | y <- [0..h-1], image <- [broad,tight]]
      image <- checked (rgbaImage (2*w) h pair)
      BS.writeFile path (encodePng image)

checks :: Renderer -> Compositor -> R.ContactMode -> R.Relief -> (Int,Int) -> IO ()
checks r c mode fx size@(w,h) = do
  let aspect = fromIntegral w/fromIntegral h
      look = R.daylight 0.066 850 (pi/2)
      plain = look { R.hazeDensity = 0, R.contactStrength = 0, R.shaftStrength = 0 }
      contact = plain { R.contactStrength = 1, R.contactRadius = 1.5 }
      sun = plain { R.sunUV = Vec2 0.5 0.5, R.sunColor = Vec3 1 0 0
                  , R.shaftStrength = 0.25, R.shaftDistance = 10 }
      air = plain { R.hazeColor = Vec3 0.75 0.375 0.5, R.hazeDensity = 0.1, R.hazeStart = 4 }
      centre = quot w 2
      row = quot h 2
      red bytes x = fromIntegral (BS.index bytes (4*(row*w + x))) :: Int
      near byte expected = abs (byte - expected) <= (1 :: Int)
      flat d = Panel (-1) 1 d d
  lens <- checked (perspectiveMat4 (pi/2) aspect 0.066 850)
  let draw panels settings = go panels []
        where
          go [] world = do
            let src = Layer Source RGBA16Float Full (pure (Frame pigment world []))
                shot = Picture [src] (R.relief fx size settings Source)
            pixelRGBA8 <$> photograph c size shot
          go (p:ps) world = withPanel r aspect p $ \mesh ->
            go ps (WorldDraw mesh Nothing lens : world)
  reference <- draw [flat 10] plain
  check "identity / alpha" $ and
    [near (fromIntegral (BS.index reference i)) target
    | (i,target) <- zip [0..BS.length reference-1] (cycle [64,96,128,159])]
  ramp <- draw [Panel (-1) 1 4 16] contact
  check "a tilted plane must not self-occlude" (ramp == reference)
  let step d = [flat 10, Panel (-1) 0 d d]
  joint <- draw (step 9.6) contact
  case mode of
    R.BroadContact -> check "near receivers darken" (red joint (centre+1) < 58)
    R.TightContact -> do
      check "a break beyond the tight cutoff stays clear" (joint == reference)
      large <- draw (step 7.5) contact { R.contactRadius = 20 }
      check "projected spacing limits a large radius" (large == reference)
  shallow <- draw (step 9.9) contact
  check "a shallow step still darkens the receiver" (red shallow (centre+1) < 63)
  check "caster stays bright" (near (red joint (centre-2)) 64)
  distant <- draw (step 2) contact
  check "no halo around a distant silhouette" (distant == reference)
  skyEdge <- draw [Panel (-1) 0 10 10] contact
  check "contact leaves clear depth alone" (skyEdge == reference)
  forM_ [1,4,10,30,75] $ \distance -> do
    layer <- draw [flat distance] air
    let expected = 0.75 - 0.5*exp (-0.1*max 0 (realToFrac distance-4) :: Double)
    check ("air at " ++ show distance) (near (red layer centre) (round (255*expected)))
  sky <- draw [] air
  check "clear depth keeps sky colour" (sky == reference)
  shaft <- draw [] sun
  solid <- draw [flat 10] sun
  check "sky admits sunlight" (near (red shaft centre) 128)
  check "equal-colour geometry blocks the sun" (solid == reference)
  let slot = [Panel (-1) (-0.08) 10 10, Panel 0.08 1 10 10]
  streak <- draw slot sun
  check "light enters through a gap" (red streak (centre + quot w 9) > 69)
  replay <- draw slot sun
  check "stationary gather" (replay == streak)
  forM_ [look { R.farClip = 0 },look { R.hazeDensity = 0/0 }] $ \bad -> do
    result <- draw (step 9.6) bad
    check "invalid settings bypass lighting" (result == reference)

-- The final readback is RGBA8. Reduce exposure only after the intermediate
-- pass so a clamp to one, a lost alpha channel or fog on the sky is visible.
checkHDR :: Renderer -> Compositor -> R.Relief -> IO ()
checkHDR r c fx = do
  let expose slot = FragmentShader $
        letExpr (SampleAt slot InterpolatedUV) $ \v -> S.rgba (S.scale 0.125 (S.xyz v)) (S.w v)
      size = (47,31)
      source = Frame (Color 4 2 0.25 0.625) [] []
      look = (R.daylight 0.066 850 0.85) { R.hazeDensity = 1, R.shaftStrength = 0 }
      aspect = 47/31
      verify bytes expected = BS.length bytes == 47*31*4 &&
        and (zipWith (\a b -> abs (fromIntegral a-b) <= (1 :: Int))
          (BS.unpack bytes) (cycle expected))
  withScreen r (expose <$> sampler id) $ \printImage -> do
    let shoot layers body =
          let hdr = Layer Source RGBA16Float Full (pure source)
              output = screen printImage size <$> colorOf Developed
          in pixelRGBA8 <$> photograph c size
               (Picture (hdr : Layer Developed RGBA16Float Full body : layers) output)
    sky <- shoot [] (R.relief fx size look Source)
    check "linear HDR and alpha through two FP16 layers" (verify sky [128,64,8,159])
    -- The light buffer has no geometry. Only the independent layer knows
    -- that this surface should be half way to the haze colour.
    lens <- checked (perspectiveMat4 0.85 aspect 0.066 850)
    let width = tan (0.85/2)
        half = look { R.hazeStart = 0, R.hazeDensity = log 2/10
                    , R.hazeColor = Vec3 2 0 0.75 }
    withPanel r aspect (Panel (-width) width 10 10) $ \mesh -> do
      let solid = Frame pigment [WorldDraw mesh Nothing lens] []
          geometry = Layer Surfaces RGBA8 Full (pure solid)
          combine = R.reliefFrame fx size half <$> colorOf Source <*> depthOf Surfaces
      lit <- shoot [geometry] combine
      check "separate light and depth preserve HDR" (verify lit [96,32,16,159])
