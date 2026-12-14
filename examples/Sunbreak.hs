-- | Sunbreak. A hill of observatories photographed twice with the same lens.
-- Run with cabal run sunbreak, or print with cabal run sunbreak -- city.png original.png
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, replicateM, unless, when)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.List qualified as List
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Geometry qualified as G
import GameIO.Graphics.Relief qualified as R
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Image (encodePng, rgbaImage)
import GameIO.Input qualified as I
import GameIO.Platform qualified as W
import System.Directory (doesPathExist, makeAbsolute)
import System.Environment (getArgs)
import System.FilePath (equalFilePath)

type Patch = G.Patch
type Paint = Color

-- The fourth channel distinguishes slate shingles and glowing windows.
stone, umber, teal, copper, pine, glass, lamp :: Paint
stone  = Color 0.66 0.49 0.34 0
umber  = Color 0.29 0.095 0.062 0
teal   = Color 0.028 0.19 0.196 0
copper = Color 0.83 0.365 0.073 0
pine   = Color 0.024 0.085 0.081 0.5
glass  = Color 0.018 0.032 0.052 0
lamp   = Color 1 0.41 0.066 1

tau :: Float
tau = 2*pi

-- Small parametric surfaces share a single upload. Both sides are visible.
patch :: Paint -> Int -> Int -> (Float -> Float -> Vec3) -> Patch
patch paint m n at = G.grid m n $ \u v ->
  let d = 0.0005
      du = G.minus (at (u+d) v) (at (u-d) v)
      dv = G.minus (at u (v+d)) (at u (v-d))
  in VertexWithNormal (at u v) (Vec2 u v) paint (G.unit (G.cross du dv))

face :: Paint -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> Patch
face paint a b c d = patch paint 1 1 $ \u v ->
  G.between (G.between a b u) (G.between c d u) v

place :: Vec3 -> Float -> Float -> [Patch] -> [Patch]
place offset k yaw = map (G.mapVertices move)
  where
    turn = G.direction (rotateYMat4 yaw)
    move vertex =
      let (p,uv,paint,n) = vertexValues vertex
      in VertexWithNormal (G.plus offset (G.times k (turn p))) uv paint (turn n)

-- Each pair is a radius and an elevation on a turned profile.
lathe :: Paint -> Int -> [(Float,Float)] -> [Patch]
lathe paint n profile = zipWith band profile (drop 1 profile)
  where
    band (a,b) (c,d) = patch paint n 1 $ \u v ->
      let r = a + v*(c-a)
      in Vec3 (r*cos (tau*u)) (b+v*(d-b)) (r*sin (tau*u))

-- A raised drum, a gallery open to the sun and a fluted copper dome.
observatory :: [Patch]
observatory =
  lathe stone 64 [(2,-3),(1.8,6.8),(2.22,7.25),(2.22,7.62),(1.97,7.72),(0,7.72)]
  ++ lathe umber 64 [(1.91,5),(2,5.16),(1.9,5.27)]
  ++ lathe copper 64 [(2.25,7.36),(2.25,7.48)]
  ++ concatMap arcade [0..15]
  ++ lathe stone 64 [(0,10.15),(1.86,10.15),(2.1,10.45),(2.1,10.68),(1.93,10.85)]
  ++ lathe copper 64 [(2.19,10.56),(2.19,10.68),(1.93,10.72)]
  ++ [patch teal 144 24 $ \u v ->
        let t = 1.56*v
            r = (1.87+0.06*cos (tau*24*u))*cos t
        in Vec3 (r*cos (tau*u)) (10.72+2.04*sin t) (r*sin (tau*u))]
  ++ [patch copper 2 20 $ \u v ->
        let a = tau*(i+(u-0.5)*0.09)/24
            t = 1.52*v
        in Vec3 (1.938*cos t*cos a) (10.72+2.048*sin t) (1.938*cos t*sin a)
     | i <- [0..23]]
  ++ lathe copper 24 [(0.41,12.67),(0.28,12.93),(0.13,13.03),(0.09,13.52),(0.03,14.48),(0,14.56)]
  ++ [patch copper 48 8 $ \u v ->
        let r = 0.45+0.032*cos (tau*v)
        in Vec3 (r*cos (tau*u)) (13.69+r*sin (tau*u)) (0.032*sin (tau*v))]
  where
    arcade i = place (Vec3 0 0 0) 1 (i*tau/16) $
      place (Vec3 0 0 1.72) 1 0
        (lathe stone 12 [(0.26,7.72),(0.26,7.98),(0.15,8.08),(0.127,9.72),
                         (0.19,9.87),(0.31,10.06),(0.31,10.2)]
        ++ lathe copper 12 [(0.18,9.66),(0.18,9.74)])
      ++ [face glass (Vec3 (-0.16) 5.45 1.88) (Vec3 0.16 5.45 1.88)
                     (Vec3 (-0.16) 6.47 1.88) (Vec3 0.16 6.47 1.88)
         ,patch copper 16 1 $ \u v ->
            let t = pi*u
                r = 0.305+0.065*v
            in Vec3 (0.331+r*cos t) (9.65+1.37*r*sin t) 1.696]

-- Distant windows cost no additional draw calls.
cottage :: Float -> [Patch]
cottage seed =
  let Color red green blue _ = if sin seed > 0.4 then teal else umber
      roof = Color red green blue 0.25
      wall = if cos seed > 0 then stone else Color 0.54 0.27 0.13 0
      h = 2.25 + 0.68*sin (2.31*seed)
      end s = Vec3 s h
      tile s = face roof (Vec3 (s*1.24) h (-1.35)) (Vec3 (s*1.24) h 1.35)
                         (Vec3 0 (h+0.94) (-1.35)) (Vec3 0 (h+0.94) 1.35)
      side s = face wall (Vec3 s (-6) (-1.23)) (Vec3 s (-6) 1.23)
                         (end s (-1.23)) (end s 1.23)
      pane x level =
        let shade = if sin (seed*3+x+level*2.5) > 0.54 then lamp else glass
            p a b = Vec3 (x+a) (h+b+level) 1.237
        in face shade (p (-0.14) (-1)) (p 0.14 (-1)) (p (-0.14) (-0.3)) (p 0.14 (-0.3))
      gable = Vec3 0 (h+0.94) 1.23
  in [ face wall (Vec3 (-1) (-6) 1.23) (Vec3 1 (-6) 1.23) (end (-1) 1.23) (end 1 1.23)
     , face wall (end (-1) 1.23) (end 1 1.23) gable gable
     , tile 1, tile (-1), side 1, side (-1) ]
     ++ [pane x level | x <- [-0.46,0.46], level <- [0,-1.57,-3.14]]
     ++ place (Vec3 0.64 h (-0.43)) 1 0 (lathe stone 4 [(0.153,0),(0.153,1.1),(0.20,1.17),(0.2,1.27),(0,1.27)])

viaduct :: [Patch]
viaduct = concat [place (Vec3 (4.2*i) 0 0) 1 0 arch | i <- [-5..5]]
  where
    arch =
      [ patch stone 24 1 $ \u v ->
          let x = 2*u-1
              y = 4.33 + 1.8*sqrt (max 0 (1-x*x))
          in Vec3 (1.8*x) (y+(6.73-y)*v) 0.6
      , patch umber 24 1 $ \u v -> Vec3 (1.8*cos (pi*u)) (4.33+1.8*sin (pi*u)) (1.2*v-0.6)
      , patch copper 24 1 $ \u v ->
          let r = 1.8+0.17*v in Vec3 (r*cos (pi*u)) (4.33+r*sin (pi*u)) 0.62
      , panel stone 1.8 2.4 (-4) 6.73 0.6
      , panel umber (-2.1) 2.1 6.7 6.83 0.68
      , panel stone (-2.1) 2.1 6.83 7.12 0.6
      , panel copper (-2.1) 2.1 7.08 7.15 0.65
      , face umber (Vec3 (-2.1) 7.15 0.65) (Vec3 2.1 7.15 0.65)
                   (Vec3 (-2.1) 7.15 (-0.65)) (Vec3 2.1 7.15 (-0.65)) ]

-- Warm windows and a dark roof give the elevated railway a scale even
-- when the carriages cross the brightest part of the sky.
train :: [Patch]
train = concat [place (Vec3 (-3.25*i) 7.16 0) 1 0 (coach i) | i <- [0..2]]
  ++ [patch glass 36 1 $ \u v ->
         Vec3 (14*u-10) (8.86 + 0.11*cos (tau*2*u) + 0.021*v) 0.35]
  ++ [panel glass x (x+0.048) 7.12 9.13 0.41 | x <- [-9.95,-3,3.9]]
  where
    coach index =
      [ panel glass (-1.59) 1.59 0.09 0.29 0.43
      , panel (Color 0.82 0.043 0.016 0) (-1.52) 1.52 0.29 1.16 0.45
      , panel copper (-1.52) 1.52 0.45 0.54 0.46
      , panel teal (-1.58) 1.58 1.16 1.26 0.49
      , panel glass (-1.2) 1.2 1.26 1.35 0.19
      , face teal (Vec3 (-1.58) 1.26 0.49) (Vec3 1.58 1.26 0.49)
                  (Vec3 (-1.58) 1.26 (-0.49)) (Vec3 1.58 1.26 (-0.49))
      , face umber (Vec3 1.52 0.25 (-0.4)) (Vec3 1.52 0.25 0.45)
                   (Vec3 1.52 1.16 (-0.4)) (Vec3 1.52 1.16 0.45)
      , panel lamp 1.45 1.54 0.42 0.53 0.46 ]
      ++ [panel lamp x (x+0.24) 0.65 1.08 0.46 | i <- [0..7], let x = i*0.36-1.38]
      ++ concat [passenger (i*0.36-1.26) | i <- [0..7], sin (i*16+index*21) > 0.2]
      ++ [panel glass x (x+0.49) 0 0.2 0.36 | x <- [-1.19,0.70]]
    passenger x =
      [ panel glass (x-0.076) (x+0.072) 0.65 0.748 0.47
      , patch glass 12 1 $ \u v ->
          Vec3 (x+v*0.056*cos (tau*u)) (0.794+v*0.064*sin (tau*u)) 0.47 ]

panel :: Paint -> Float -> Float -> Float -> Float -> Float -> Patch
panel paint a b l h z = face paint (Vec3 a l z) (Vec3 b l z) (Vec3 a h z) (Vec3 b h z)

swifts :: [Patch]
swifts =
  [ patch glass 10 1 $ \u v ->
      let t = u*2-1
      in Vec3 (x+k*t) (y+k*(bank*t+0.33*sin (abs t*3)+v*0.22*(1-abs t))) (z+t*0.05)
  | (x,y,z,k,bank) <- [(-4.8,12.3,1,0.38,0.1),(-3.18,12.95,2,0.31,-0.1),
                        (-2.32,12.4,1,0.43,0.34),(-0.68,13.72,-2,0.18,0.11),
                        (-2.6,13.29,-2,0.23,-0.29),(-0.56,12,-3,0.15,-0.2)] ]

cypress :: [Patch]
cypress = lathe umber 7 [(0.09,0),(0.075,2)] ++
  [ patch pine 19 38 $ \u v ->
      let a = tau*u
          fringe = 1 + 0.058*cos (7*a+sin (v*43)*5) + 0.044*sin (11*a+v*79+cos (a*13)*9)
          radius = 0.52*fringe*sqrt (max 0 (sin (pi*v)))*(1.39-v)
      in Vec3 (radius*cos a+0.11*v*v) (0.85+4.45*v) (radius*sin a) ]

town :: [Patch]
town =
  place (Vec3 4.4 0 (-0.9)) 1 0.12 observatory
  ++ place (Vec3 (-11) 0 (-6)) 0.88 0 observatory
  ++ place (Vec3 (-10) 2 (-21)) 0.75 0.23 observatory
  ++ place (Vec3 19 1 (-15)) 0.76 (-0.2) observatory
  ++ place (Vec3 0 0 (-3)) 1 (-0.16) (viaduct ++ train)
  ++ swifts
  ++ concat [ place (Vec3 x y z) k 0 cypress | (x,y,z,k) <-
     [(-6,1,10,1.9),(-5.2,1,9,1.3),(-9,1,6,1.7),(-7,1,4,1.1),
      (8,2,8,1.24),(9,1,9,1.66),(2,1,3,0.92),(-5,1,-7,1.72)] ]
  ++ concat
     [ let seed = 13.76*i+36.74*j
           x = 2.85*i + 0.6*sin seed
           z = 11 - 3.2*j + 0.35*cos seed
           hill = 0.34*abs x + 1.25*sin (0.24*x+0.3*j)
           y = hill - 1 + 0.46*cos (2*seed)
       in place (Vec3 x y z) (1 + 0.14*cos seed) (0.64*sin (seed*5)) (cottage seed)
     | j <- [0..16], i <- [-15..15], abs i < 4+j
     , j /= 4, j /= 3 || abs i > 2 ]
  ++ [patch glass 256 1 $ \u v ->
        let x = 170*u - 85
            y = 6 + 7*sin (10*u) + 4*cos (24*u) + 1.3*sin (240*u) + 0.7*cos (375*u)
        in Vec3 x (v*(y+12)-12) (-76)]

sunPosition :: Vec2
sunPosition = Vec2 0.578 0.345

sky :: FragmentShader
sky = FragmentShader $
  let Vec2 u v = sunPosition
      p = InterpolatedUV
      d = S.norm ((p - S.v2 (FloatLiteral u) (FloatLiteral v)) * S.v2 (16/9) 1)
      band = S.smoothstep 0.02 0.46 (S.y p)
      blue = S.mix (S.v3 0.015 0.112 0.26) (S.v3 1.82 0.72 0.125) band
      q = p*S.v2 6 37
      clouds = S.noise2 q + 0.37*S.noise2 (S.scale 2.5 q) + 0.13*S.noise2 (S.scale 6 q)
      vapor = S.smoothstep 0.74 1.28 clouds
      disc = 8*(1-S.smoothstep 0.041 0.042 d)
      halo = 0.013/(0.003+d*d)
  in S.rgba (blue + S.scale (disc + halo + 0.5*vapor) (S.v3 1 0.47 0.125)) 1

painted :: FragmentShader
painted = FragmentShader $
  let p = InterpolatedPosition
      eye = S.unit (S.v3 0 9.5 22 - p)
      n = InterpolatedNormal
      normal = S.choose (Compare Less (S.dot eye n) 0) (-n) n
      tag = S.w InterpolatedColor
      shingle = S.smoothstep 0.1 0.2 tag * (1 - S.smoothstep 0.3 0.4 tag)
      rows = S.x InterpolatedUV*12
      tiles = S.v2 (S.y InterpolatedUV*14 + 0.5*S.floorE rows) rows
      texel = S.fract tiles
      seams = S.smoothstep 0 0.105 (S.minE (S.x texel) (S.y texel))
      leaves = S.smoothstep 0.4 0.45 tag * (1-S.smoothstep 0.55 0.6 tag)
      flecks = S.noise2 (S.v2 (S.x p) (S.y p) * S.v2 37 22)
      grain = 0.75 + 0.3*S.noise2 (S.floorE tiles)
      roof = 0.53 + 0.63*seams*grain
      material = S.scale (S.mix 1 roof shingle) (S.xyz InterpolatedColor)
      up = S.saturate (S.y normal)
      sun = S.saturate (S.dot normal (S.unit (S.v3 0.11 0.125 (-1))))
      bounce = S.scale (0.46+0.47*up-0.24*S.x normal) (S.v3 0.148 0.213 0.41)
      glints = S.mix (2.6*sun) (0.21*sun + flecks*flecks*0.36) leaves
      gleam = S.scale (glints + 3.9*S.smoothstep 0.6 1 tag) (S.v3 1 0.64 0.25)
      brass = S.smoothstep 0.71 0.8 (S.x material) * (1 - S.smoothstep 0.1 0.2 (S.z material))
      rim = S.scale (brass*(0.39 + 1.85*up)) (S.v3 1 0.69 0.19)
  in S.rgba (material * (bounce + gleam + rim)) 1

display :: TextureSlot -> FragmentShader
display slot = FragmentShader $
  let rgb = S.xyz (SampleAt slot InterpolatedUV)
      corner = S.dot (InterpolatedUV-0.5) (InterpolatedUV-0.5)
      exposed = S.scale (1-1.12*corner) rgb
      grain = S.noise2 (S.xy FragmentCoordinates) - 0.5
  in S.rgba (S.filmic exposed ** (1/2.2) + S.splat (0.022*grain)) 1

data LayerName = World | Lit deriving (Eq, Ord, Show)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

main :: IO ()
main = getArgs >>= \args -> case args of
  [] -> viewer False
  ["--check"] -> viewer True
  [city,original] -> do
    a <- makeAbsolute city
    b <- makeAbsolute original
    when (equalFilePath a b) (fail "Choose two distinct output paths.")
    forM_ [a,b] $ \path -> do
      exists <- doesPathExist path
      when exists (fail ("Output already exists: " ++ path))
    (before,after) <- withOffscreenRenderer (photographs True)
    forM_ [(after,a),(before,b)] $ \(FramePixels w h rgba,path) -> do
      image <- checked (rgbaImage w h rgba)
      BS.writeFile path (encodePng image)
  _ -> fail "Usage: sunbreak [CITY.png ORIGINAL.png | --check]"

photographs :: Bool -> Renderer -> IO (FramePixels,FramePixels)
photographs measure r = do
  let size = (1600,900)
      angle = 0.78
      look = (R.daylight 0.066 850 angle)
        { R.hazeStart = 21, R.hazeDensity = 0.018, R.hazeColor = Vec3 0.22 0.228 0.44
        , R.sunUV = sunPosition, R.sunColor = Vec3 1 0.38 0.092, R.shaftStrength = 0.83
        , R.shaftDistance = 32, R.contactStrength = 0.82, R.contactRadius = 1.3 }
  view <- checked (lookAtMat4 (Vec3 0 9.5 22) (Vec3 0 6 (-12)) (Vec3 0 1 0))
  lens <- checked (perspectiveMat4 angle (16/9) (R.nearClip look) (R.farClip look))
  scene <- checked (G.combine town)
  withCompositor r $ \c ->
    withScreen r (pure sky) $ \back ->
    withScreen r (display <$> sampler id) $ \finish ->
    R.withRelief r $ \fx ->
    bracket (createMesh r scene) (destroyMesh r) $ \mesh ->
    bracket (createMaterial r (MaterialConfig WorldDepth defaultVertexShader painted))
            (destroyMaterial r) $ \material -> do
      -- Render four samples per output pixel for the two prints. The
      -- following timed rehearsals use native resolution on every pass.
      let world dims = FrameWithBackground (Color 0 0 0 1) [screenBatch back dims ()]
                    [WorldDrawWith mesh material (ShaderInputs [] []) (multiplyMat4 lens view)] []
          picture dims@(width,height) target = Picture
            [ Layer World RGBA16Float (Fixed width height) (pure (world dims))
            , Layer Lit RGBA16Float (Fixed width height) (R.relief fx dims look World) ]
            (screen finish size <$> colorOf target)
          native = picture size Lit
          printLayer = photograph c size . picture (3200,1800)
      after <- printLayer Lit
      before <- printLayer World
      when measure $ do
        putStrLn (rendererAdapterName r)
        rehearse c size native
        reports <- replicateM 31 (rehearsalReport c size native)
        let timings = sort [t/1e6 | report <- reports, [_,pass,_] <- [reportPasses report]
                             , Just t <- [passGPUNSec pass]]
        case splitAt 15 timings of
          (_,median:rest) | length rest == 15 -> putStrLn ("Relief GPU median in ms (31 samples) " ++ show median)
          _ -> putStrLn "GPU timestamps unavailable"
      pure (before,after)

-- Only the two finished prints are needed while sliding the divider.
-- The scene and its full-resolution HDR attachments have left scope.
viewer :: Bool -> IO ()
viewer check = open (W.WindowConfig title 1152 648) $ \window ->
  withRenderer window $ \r -> do
    (before,after) <- photographs False r
    let upload (FramePixels w h rgba) =
          bracket (createTextureRGBA8With r Linear w h rgba) (destroyTexture r)
        bindings = wipe <$> sampler (\(a,_,_) -> a) <*> sampler (\(_,b,_) -> b)
                        <*> parameter (\(_,_,p) -> p)
    upload before $ \a -> upload after $ \b ->
      withScreen r bindings $ \effect -> do
        let frame size@(w,h) divider = screen effect size (a,b,Vec4 sx sy divider width)
              where
                sx = horizontalScale size
                sy = max 1 (16 * fromIntegral h / (9 * fromIntegral w))
                width = sx / fromIntegral w
        if check then checkViewer window r frame else do
          W.setGamepadInput window True
          W.showWindow window
          let loop previous split input = do
                events <- W.pollWindowEventsStamped window
                size@(w,h) <- W.windowFramebufferSize window
                let (state,changes) = I.reduceInput input events
                    next = List.foldl' (adjust size) split (map snd changes)
                    again p = loop p next state
                unless (any (close . W.windowEvent) events) $
                  if w <= 0 || h <= 0 then threadDelay 30000 >> again Nothing
                  else if previous == Just (size,next)
                    then threadDelay 12000 >> again previous
                    else do
                      status <- renderFrame r (frame size next)
                      if status == FramePresented then again (Just (size,next))
                        else threadDelay 16000 >> again Nothing
          loop Nothing 0.35 I.initialInput
  where
    open = if check then W.withWindowVisibility False else W.withDeferredWindow
    title = "Sunbreak    Move to compare    |    Space or A for full views    |    Esc to close"
    close W.CloseRequested = True
    close (W.WindowKeyChanged k) = W.keyDown k && W.keyVirtual k == 27
    close _ = False

horizontalScale :: (Int,Int) -> Float
horizontalScale (w,h) = max 1 (9 * fromIntegral w / (16 * fromIntegral (max 1 h)))

adjust :: (Int,Int) -> Float -> I.InputChange -> Float
adjust size@(w,_) split event = case event of
  I.InputPointer x _ -> bound (0.5 + horizontalScale size * ((fromIntegral x+0.5)/fromIntegral (max 1 w) - 0.5))
  I.InputKey edge k | edge /= I.KeyReleased -> case W.keyVirtual k of
    32 | edge == I.KeyPressed -> toggle
    37 -> bound (split - 0.025)
    39 -> bound (split + 0.025)
    _ -> split
  I.InputGamepad _ change
    | I.buttonPressed I.PadA change -> toggle
    | I.buttonPressed I.PadLeft change -> bound (split - 0.025)
    | I.buttonPressed I.PadRight change -> bound (split + 0.025)
    | let x = fst (I.leftStick (I.padAfter change))
    , x /= 0 && x /= fst (I.leftStick (I.padBefore change)) -> bound (0.5 + 0.5*x)
  _ -> split
  where
    bound = max 0 . min 1
    toggle = if split == 0 then 1 else 0

wipe :: TextureSlot -> TextureSlot -> UniformSlot -> FragmentShader
wipe a b settings = FragmentShader $
  let p = Uniform settings
      uv = 0.5 + (InterpolatedUV - 0.5) * S.xy p
      x = S.x uv
      divider = S.z p
      inset = S.minE divider (1-divider)
      edge = S.maxE (abs (x-0.5)) (abs (S.y uv-0.5))
      line = BoolBinary Both (Compare Greater inset 0) (Compare Less (abs (x-divider)) (S.w p))
      sheet = S.choose (Compare Less x divider) (SampleAt a uv) (SampleAt b uv)
      ink = S.choose line (S.v4 1 0.85 0.53 1) sheet
  in S.choose (Compare Less edge 0.5) ink (S.v4 0.035 0.03 0.06 1)

-- Compare the two sides of the actual display shader against the same
-- shader at both endpoints. Exercise presentation on a hidden window too.
checkViewer :: W.Window -> Renderer -> ((Int,Int) -> Float -> Frame) -> IO ()
checkViewer window r frame = do
  let size = (320,180)
      space = I.InputKey I.KeyPressed (W.KeyMessage 32 0 False True False)
      lit = adjust size 0.5 space
      plain = adjust size lit space
      mid = adjust size plain (I.InputPointer 159 0)
      sample = I.WindowGamepad I.Pad1 . Just
      press = sample (I.padSample [I.PadA] (0,0) (0,0) 0 0)
      events = zipWith (\n e -> I.TimedWindowEvent n n e) [0..]
        [I.WindowFocusChanged True,press,sample I.neutralSample,press,press,
         sample (I.padSample [] (32767,0) (0,0) 0 0),I.WindowGamepad I.Pad1 Nothing]
      (_,changes) = I.reduceInput I.initialInput events
  unless (scanl (adjust size) 0.5 (map snd changes) == [0.5,0.5,0.5,0.5,0,1,1])
    (fail "Sunbreak pad comparison")
  unless (lit == 0 && plain == 1 && abs (mid-0.5) < 0.002) (fail "Sunbreak controls")
  bracket (createRenderTarget r RGBA8 320 180) (destroyRenderTarget r) $ \target -> do
    let photo split = pixelRGBA8 <$> renderOffscreenReadback r [RenderPass target (frame size split)] target
        crop left bytes = BS.concat
          [BS.take (156*4) (BS.drop (4*(320*y+left)) bytes) | y <- [0..179]]
    a <- photo plain
    b <- photo lit
    mix <- photo mid
    unless (crop 0 a /= crop 0 b && crop 164 a /= crop 164 b &&
            crop 0 mix == crop 0 a && crop 164 mix == crop 164 b) (fail "Sunbreak wipe")
  let showOne 0 = fail "Sunbreak presentation timed out"
      showOne attempts = do
        _ <- W.pollWindowEvents window
        actual <- W.windowFramebufferSize window
        status <- renderFrame r (frame actual mid)
        unless (status == FramePresented) (threadDelay 16000 >> showOne (attempts-1))
  showOne (32::Int)
  putStrLn ("Sunbreak comparison passed on " ++ rendererAdapterName r)
