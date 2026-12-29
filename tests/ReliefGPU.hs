-- Offscreen regression checks. The fixtures use real projected triangles
-- and D32 attachments. No shader evaluator supplies the expected values.
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, when)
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
  [] -> runChecks Nothing Nothing
  ["--capture", path] -> fresh path >> runChecks (Just path) Nothing
  ["--capture-motion", path] -> fresh path >> runChecks Nothing (Just path)
  ["--emit-spirv", path] -> emit R.reliefBindings path
  ["--emit-tight-spirv", path] -> emit (R.reliefBindingsFor R.TightContact) path
  ["--emit-stable-spirv", path] -> emit R.stableReliefBindings path
  _ -> fail "Usage: relief-gpu [--capture PNG | --capture-motion PNG | --emit[-tight|-stable]-spirv PATH]"
  where
    fresh path = do
      exists <- doesPathExist path
      when exists (fail ("Output already exists: " ++ path))
    emit bindings path = do
      (program,_) <- checked (compileBindings bindings)
      BL.writeFile path (toLazyByteString (foldMap word32LE (compileFragmentShader program)))

runChecks :: Maybe FilePath -> Maybe FilePath -> IO ()
runChecks output motion = withOffscreenRenderer $ \r -> withCompositor r $ \c ->
  R.withRelief r $ \broad ->
  R.withReliefMode r R.TightContact $ \tight ->
  R.withStableRelief r $ \stable -> do
    putStrLn (rendererAdapterName r)
    forM_ [(Wide,broad),(Local,tight),(Local,stable)] $ \(extent,fx) -> do
      forM_ [(257,129),(192,256)] $ \size -> checks r c extent fx size
      checkHDR r c fx
    forM_ [(300,180),(600,360),(1200,720)] $ \size ->
      contactChart r c broad tight stable size (if size == (600,360) then output else Nothing)
    movingStrip r c broad tight stable 0.78 0.72 motion
    movingStrip r c broad tight stable 0.83 0.84 Nothing
    distantCamera r c
    movingModel r c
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
contactChart :: Renderer -> Compositor -> R.Relief -> R.Relief -> R.Relief
             -> (Int,Int) -> Maybe FilePath -> IO ()
contactChart r c fx local compact size@(w,h) output = do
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
    stable <- draw compact look
    report "stable" stable
    check "compact shading rejects the suspended strip" (leftHalf stable == leftHalf plain)
    check "compact shading keeps the crease" (loss stable 60 > 1)
    check "compact shading leaves the card flat" (loss stable 45 == 0)
    forM_ output $ \path -> do
      let pair = BS.concat [row y image | y <- [0..h-1], image <- [broad,tight]]
      image <- checked (rgbaImage (2*w) h pair)
      BS.writeFile path (encodePng image)

-- A two-pixel strip moves over an untextured sheet. Each row of the
-- capture is a different frame. No shadow map, blur or history. Subtract
-- a contact-off reference for each position to exclude the strip itself.
movingStrip :: Renderer -> Compositor -> R.Relief -> R.Relief -> R.Relief
            -> Float -> Float -> Maybe FilePath -> IO ()
movingStrip r c broad tight stable radius strength output = do
  let size@(w,h) = (480,360)
      aspect = fromIntegral w / fromIntegral h
      camera = R.daylight 0.5 850 (pi/2)
      look = camera { R.hazeDensity = 0, R.shaftStrength = 0
                    , R.contactRadius = radius, R.contactStrength = strength }
      background = Color 0.96 0.88 0.73 1
      bar = Color 0.04 0.28 0.29 1
      quad :: Int -> Int -> Float -> Color -> [Vertex]
      quad lo hi d colour =
        let v x y = Vertex ((2*fromIntegral x/fromIntegral w-1)*aspect*d) (y*d) (-d) 0 0 colour
        in [v lo 1,v hi 1,v hi (-1),v lo (-1)]
      cut y image = BS.take (80*4) (BS.drop ((y*w+div w 2-40)*4) image)
      red bytes x = fromIntegral (BS.index bytes (4*(div h 2*w+x))) :: Int
  lens <- checked (perspectiveMat4 (pi/2) aspect 0.5 850)
  let render shift distance = do
        let l = div w 2 + shift
            sheet = quad 0 w distance background
            edge = quad l (l+2) (distance-0.04) bar
        patch <- checked (meshData (sheet ++ edge) [0,1,2,0,2,3,4,5,6,4,6,7])
        bracket (createMesh r patch) (destroyMesh r) $ \mesh -> do
          let src = Layer Source RGBA16Float Full (pure (Frame background [WorldDraw mesh Nothing lens] []))
              draw fx settings = pixelRGBA8 <$> photograph c size (Picture [src] (R.relief fx size settings Source))
          off <- draw stable look { R.contactStrength = 0 }
          let loss bytes x = red off x - red bytes x
              outside bytes = maximum [loss bytes x | x <- [l-36..l+37], x < l-2 || x > l+3]
          wide <- draw broad look
          fine <- draw tight look
          near <- draw stable look
          check "both sparse searches leave offset marks" (outside wide > 5 && outside fine > 5)
          check "moving strip leaves no remote shade" (outside near == 0)
          check "moving strip retains local shade on both sides" (min (loss near (l-1)) (loss near (l+2)) > 10)
          when (shift == 0 && distance == 4) $ printf "radius %.2f: peak outside two pixels %d / %d / %d, stable at edge %d\n"
            radius (outside wide) (outside fine) (outside near) (loss near (l-1))
          pure [wide,fine,near]
  strips <- forM [-9,-6..9] $ \shift -> do
    images <- render shift 4
    pure (BS.concat [cut y image | y <- [170..189], image <- images])
  forM_ output $ \path -> do
    image <- checked (rgbaImage 240 (20*length strips) (BS.concat strips))
    BS.writeFile path (encodePng image)
  -- Keep the projected shape fixed. A change in distance alone can move
  -- a rounded search tap by an entire pixel.
  let crossing = 0.13 * radius * fromIntegral h / (2 * 3.5)
  a <- render 0 (crossing-0.015)
  b <- render 0 (crossing+0.015)
  let change u v = maximum [abs (red u x - red v x) | x <- [0..w-1]]
      differences = zipWith change a b
  putStrLn ("peak red change after a 0.03 depth shift: " ++ show differences)
  case differences of
    [wide,fine,near] -> check "subpixel tap motion" (wide > 4 && fine > 4 && near <= 2)
    _ -> fail "expected three contact results"

-- Read the rasterised depth back in units of one D32 step in [0.5,1).
-- All test coordinates are exactly representable, even after translation.
distantCamera :: Renderer -> Compositor -> IO ()
distantCamera r c = do
  let n = 0.5
      f = 850
      offset = 14000
      size = (33,33)
      vertex = VertexShader (S.projectPosition n f (S.v3 0 0 (FloatLiteral offset)) VertexPosition)
                 VertexUV VertexColor
      material = MaterialConfig WorldDepth vertex defaultFragmentShader
      probe samplerSlot reference = FragmentShader $
        let d = S.x (SampleAt samplerSlot InterpolatedUV)
            errorSteps = abs (d - S.x (Uniform reference)) * (16777216/255)
        in S.v4 errorSteps d 0 1
  lens <- checked (perspectiveMat4 (pi/2) 1 n f)
  view <- checked (lookAtMat4 (Vec3 0 0 offset) (Vec3 0 0 (offset-1)) (Vec3 0 1 0))
  let matrix = multiplyMat4 lens view
  bracket (createMaterial r material) (destroyMaterial r) $ \program ->
    withScreen r (probe <$> sampler fst <*> parameter snd) $ \readDepth ->
    forM_ [8,32,128] $ \distance -> do
      let v x y = Vertex (x*distance) (y*distance) (offset-distance) 0 0 pigment
          ideal d = (1 - 0.5/d) / (1 - 0.5/850) :: Double
          expected = realToFrac (ideal (realToFrac distance))
      panel <- checked (meshData [v (-1) 1,v 1 1,v 1 (-1),v (-1) (-1)] [0,1,2,0,2,3])
      bracket (createMesh r panel) (destroyMesh r) $ \mesh -> do
        let sample world = do
              let src = Layer Source RGBA8 Full (pure (Frame pigment [world] []))
                  finish = screen readDepth size <$> ((,Vec4 expected 0 0 0) <$> depthOf Source)
              bytes <- pixelRGBA8 <$> photograph c size (Picture [src] finish)
              pure (fromIntegral (BS.index bytes (4*(16*33+16))) :: Int)
        old <- sample (WorldDraw mesh Nothing matrix)
        new <- sample (WorldDrawWith mesh program (ShaderInputs [] []) matrix)
        printf "depth at %.0f: ordinary %d, relative %d D32 steps (capped at 255)\n" distance old new
        check "depth after a long translation" (new <= 2)

-- Move a rotating plate and the camera together by 14 km. Compare
-- the actual D32 samples before the RGBA8 readback. Coverage alone can
-- remain unchanged while the reconstructed shadow receiver moves.
movingModel :: Renderer -> Compositor -> IO ()
movingModel r c = do
  let size@(w,h) = (192,128)
      point x y = Vertex x y 0 0 0 pigment
      compareDepth origin relative ordinary = FragmentShader $
        let depth slot = S.x (SampleAt slot InterpolatedUV)
            ref = depth origin
            different slot = S.choose (Compare EqualF (depth slot) ref) 0 1
            covered slot = S.choose (Compare Less (depth slot) 1) 1 0
        in S.v4 (different relative) (different ordinary) (covered origin) (covered relative)
      inputs = compareDepth <$> sampler (\(a,_,_) -> a) <*> sampler (\(_,b,_) -> b)
                            <*> sampler (\(_,_,d) -> d)
  plate <- checked (meshData [point (-4) 2,point 4 2,point 4 (-2),point (-4) (-2)] [0,1,2,0,2,3])
  lens <- checked (perspectiveMat4 1.1 1.5 0.5 850)
  bracket (createMesh r plate) (destroyMesh r) $ \mesh ->
    withScreen r inputs $ \comparePass -> do
      frames <- forM [0..25 :: Int] $ \i -> do
        let t = fromIntegral i
            ray = Vec3 (0.12+0.000035*t) 0.025 (-1)
            up = Vec3 0 1 0
            eye = Vec3 (t/32) 1 (14000+t/16)
            pose at = multiplyMat4 (translateMat4 at) (rotateYMat4 (0.04*t))
            world = pose (Vec3 (2+t/8) 2 (13980+t/8))
            local = pose (Vec3 (2+3*t/32) 1 (-20+t/16))
            layer key matrix = Layer key RGBA8 Full (pure (Frame pigment [WorldDraw mesh Nothing matrix] []))
            finish = screen comparePass size <$>
              ((,,) <$> depthOf Source <*> depthOf Surfaces <*> depthOf Developed)
        rotation <- checked (lookAtMat4 (Vec3 0 0 0) ray up)
        camera <- checked (relativeCamera lens eye ray up)
        let reference = multiplyMat4 lens (multiplyMat4 rotation local)
            absolute = multiplyMat4 (projectModel camera identityMat4) world
            layers = [layer Source reference, layer Surfaces (projectModel camera world)
                     ,layer Developed absolute]
        bytes <- pixelRGBA8 <$> photograph c size (Picture layers finish)
        let offsets = [0,4..4*w*h-4]
            count k = length [() | j <- offsets, BS.index bytes (j+k) /= 0]
            hits = count 2
        check "rotating plate is visible" (hits > 100 && hits < w*h)
        check "translated coverage" (all (\j -> BS.index bytes (j+2) == BS.index bytes (j+3)) offsets)
        check "translated D32" (count 0 == 0)
        pure (hits,count 1)
      check "plate changes in projection" (or (zipWith (\a b -> fst a /= fst b) frames (drop 1 frames)))
      printf "moving model: %d frames, %d covered samples, D32 mismatches ordinary %d / relative 0\n"
        (length frames) (sum (map fst frames)) (sum (map snd frames))

data Extent = Wide | Local

checks :: Renderer -> Compositor -> Extent -> R.Relief -> (Int,Int) -> IO ()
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
    Wide -> check "near receivers darken" (red joint (centre+1) < 58)
    Local -> do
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
