-- A clock above the frame casts its shadow on a porcelain orrery.
-- Run with cabal run beacon -- 3.2 lamps.png
module Main (main, render) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Fixed (mod')
import Data.Maybe (maybeToList)
import Data.Word (Word32)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import qualified GameIO.Graphics.Geometry as G
import qualified GameIO.Graphics.Lighting as L
import GameIO.Graphics.Program
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import GameIO.Image (encodePng, rgbaImage)
import System.Environment (getArgs)
import Text.Read (readMaybe)

type Time = Float

tau :: Float
tau = 2*pi

-- One mesh, two views. RGB carries linear albedo, alpha flags lit bulbs.
-- The two extra vertex channels carry roughness and metallic weight.
data Finish = Finish Color Float Float

ivory, rose, blue, brass, ink, flame, slate :: Finish
ivory = Finish (Color 0.85 0.86 0.74 0) 0.36 0
rose  = Finish (Color 0.57 0.22 0.16 0) 0.44 0
blue  = Finish (Color 0.008 0.045 0.057 0) 0.38 0.09
brass = Finish (Color 0.91 0.53 0.135 0) 0.27 0.94
ink   = Finish (Color 0.012 0.008 0.015 0) 0.21 0
flame = Finish (Color 1 0.49 0.09 1) 0.32 0.35
slate = Finish (Color 0.023 0.057 0.071 0) 0.54 0.15

patch :: Finish -> Int -> Int -> (Float -> Float -> Vec3) -> G.Patch
patch (Finish paint rough metal) m n at = G.grid m n $ \u v ->
  let d = 0.0005
      t = max d (min (1-d) v)
      du = G.minus (at (u+d) t) (at (u-d) t)
      dv = G.minus (at u (t+d)) (at u (t-d))
      normal = G.unit (G.cross dv du)
  in VertexWithDetails (at u v) (Vec2 u v) paint normal (Vec2 rough metal)

place :: Vec3 -> Mat4 -> G.Patch -> G.Patch
place origin rotation = G.mapVertices $ \vertex ->
  let (p,uv,c,n) = vertexValues vertex
  in VertexWithDetails (G.plus origin (G.point rotation p)) uv c
       (G.direction rotation n) (vertexExtra vertex)

oval :: Finish -> Vec3 -> Vec3 -> Float -> G.Patch
oval paint center (Vec3 a b c) tilt = place center (G.rotateZMat4 tilt) $
  patch paint 36 24 $ \u v ->
    let t = tau*u
        q = pi*(v-0.5)
    in Vec3 (a*cos t*cos q) (b*sin q) (c*sin t*cos q)

ball :: Finish -> Vec3 -> Float -> G.Patch
ball paint center r = oval paint center (Vec3 r r r) 0

lathe :: Finish -> (Float -> (Float,Float)) -> Int -> G.Patch
lathe paint profile n = patch paint 128 n $ \u v ->
  let (r,h) = profile v in Vec3 (r*cos (tau*u)) h (r*sin (tau*u))

ring :: Finish -> Float -> Float -> Float -> G.Patch
ring paint height radius width =
  lathe paint (\v -> (radius+width*cos (tau*v), height+width*sin (tau*v))) 12

-- Tilt the head as one local group so the eyes follow the star.
rabbit :: Float -> [G.Patch]
rabbit phase = map (place (Vec3 0.19 0.37 0) (rotateYMat4 (-0.33))) $
  [ oval ivory (Vec3 0 0.5 0) (Vec3 0.43 0.58 0.38) 0
  , ball ivory (Vec3 0.32 0.26 (-0.32)) 0.19
  , ring brass 0.82 0.362 0.03
  , ball brass (Vec3 0 0.74 0.37) 0.075
  ] ++ concatMap foot [-1,1] ++ map headPose face
  where
    foot side =
      [ oval ivory (Vec3 (0.245*side) 0.115 0.16) (Vec3 0.2 0.145 0.32) 0
      , oval ivory (Vec3 (0.254*side) 0.57 0.32) (Vec3 0.135 0.285 0.14) (0.52*side) ]
    headPose = place (Vec3 (-0.06) 1.19 0.085) (multiplyMat4 tilt (G.rotateXMat4 (-0.53)))
    tilt = G.rotateZMat4 (0.12+0.046*sin (4*phase-1))
    face =
      [ oval ivory (Vec3 0 0 0) (Vec3 0.55 0.49 0.46) 0
      , oval rose (Vec3 0 (-0.095) 0.451) (Vec3 0.044 0.028 0.021) 0
      ] ++ concatMap sideFace [-1,1]
    sideFace side =
      [ oval ivory (Vec3 (0.238*side) 0.698 0) (Vec3 0.145 0.531 0.127) (-0.19*side)
      , oval rose (Vec3 (0.246*side) 0.745 0.071) (Vec3 0.095 0.391 0.065) (-0.19*side)
      , oval ink (Vec3 (0.235*side) 0 0.414) (Vec3 0.041 0.061 0.038) 0
      , ball ivory (Vec3 (0.235*side-0.008) 0.026 0.444) 0.009 ]

-- Inlay diamonds along the profile of the turned plinth.
stand :: [G.Patch]
stand =
  [ patch slate 1 1 (\u v -> Vec3 (80*u-40) 0 (80*v-40))
  , lathe blue (\v -> (1.24-0.085*sin (pi*v),0.025+0.3*v)) 18
  , lathe blue (\v -> (1.23*(1-v),0.324+0.05*v)) 4
  , ring brass 0.045 1.23 0.044, ring brass 0.324 1.22 0.035
  , ring brass 0.347 0.79 0.012
  , arch (ring brass 0 1.43 0.038), arch (ring brass 0 1.51 0.01)
  ] ++ map inlay [0..47] ++
  [ arch (ball brass (Vec3 (1.47*cos a) 0 (1.47*sin a)) 0.041)
  | k <- [0..23 :: Int], let a = tau*fromIntegral k/24 ]
  where
    inlay :: Int -> G.Patch
    inlay k = patch brass 6 4 $ \u v ->
      let a = tau * (fromIntegral k+0.32*(u-0.5))/48
          spanY = if even k then 0.48 else 0.21
          t = 0.5 + spanY*(v-0.5)*(1-abs (2*u-1))
          r = 1.246-0.085*sin (pi*t)
      in Vec3 (r*cos a) (0.025+0.3*t) (r*sin a)
    arch = place (Vec3 0 1.46 (-0.36)) (G.rotateXMat4 (pi/2))

-- Both pendants swing about fixed links. The same transform also locates
-- the little bulb inside the star.
pendulum :: Float -> Float -> (Vec3,Mat4)
pendulum phase side =
  let x = side*0.94
      pivot = Vec3 x (1.46+sqrt (1.43*1.43-x*x)) (-0.36)
      angle = 0.135*sin (4*phase+side)
  in (pivot,G.rotateZMat4 angle)

pendants :: Float -> [G.Patch]
pendants phase = hang (-1) star ++ hang 1 moon
  where
    hang side charm = map (uncurry place (pendulum phase side)) (charm : map link [0..9])
    link :: Int -> G.Patch
    link k = place (Vec3 0 (-0.049*fromIntegral k) 0) (rotateYMat4 (if even k then 0.91 else -0.42)) $
      patch brass 16 6 $ \u v ->
        let r = 0.019+0.0065*cos (tau*v)
        in Vec3 (r*cos (tau*u)) (1.7*r*sin (tau*u)) (0.0065*sin (tau*v))
    star = patch flame 96 1 $ \u v ->
      let a = tau*u
          r = v*(0.076+0.178*(0.5+0.5*cos (4*a)) ** 5)
      in Vec3 (r*cos a) (r*sin a-0.708) (0.065*(1-v))
    moon = patch brass 56 20 $ \u v ->
      let a = 4.13*(u-0.5)
          r = 0.23+0.077*sin (pi*u)*cos (tau*v)
      in Vec3 (-0.11-r*cos a) (r*sin a-0.66) (0.078*sin (pi*u)*sin (tau*v))

-- Leave empty space between ticks for the sun. Advancing the rim by
-- one hour mark per loop brings the same tick pattern back into view.
sun :: Vec3
sun = Vec3 (-4.7) 6 2.1

clock :: Float -> [G.Patch]
clock t =
  [ rim 2.95 20, rim 2.80 2.84, rim 2.23 2.26
  , tick 0 2.21 0.034 (t+0.83), tick 0 1.73 0.059 (4.9-t) ]
  ++ [ if mod k 5 == 0 then tick 2.31 2.78 0.063 a else tick 2.61 2.78 0.017 a
     | k <- [0..59 :: Int], let a = tau*fromIntegral k/60+t/12 ]
  where
    roof = G.plus sun (Vec3 0 0 (-0.14))
    rim a b = place roof identityMat4 (lathe brass (\v -> (a+(b-a)*v,0)) 1)
    tick a b width angle = place roof (rotateYMat4 angle) $
      patch brass 1 1 (\u v -> Vec3 (width*(2*u-1)) 0 (a+(b-a)*v))

-- Geometry and the light table share these positions.
data Lamp = Lamp Vec3 Vec3

orbit :: Float -> Vec3
orbit a = Vec3 (1.48*cos a) (0.73+0.28*cos a) (1.48*sin a)

lights :: Float -> [Lamp]
lights phase =
  let (pivot,turn) = pendulum phase (-1)
      star = G.plus pivot (G.point turn (Vec3 0 (-0.708) 0))
  in [ Lamp star (Vec3 0.62 0.25 0.04)
     , Lamp (orbit (phase+0.5)) (Vec3 1.42 0.47 0.08)
     , Lamp (orbit (phase+0.5+pi)) (Vec3 0.06 0.61 0.92) ]

bulb :: Lamp -> G.Patch
bulb (Lamp center (Vec3 red green blueChannel)) =
  ball (Finish (Color red green blueChannel 1) 0.3 0) center 0.062

-- Small enamel sparks trace the two orbits without adding extra lights.
trails :: Float -> [G.Patch]
trails phase =
  [ let strength = 1-fromIntegral i/11
        center = orbit (phase+0.5+offset-0.065*fromIntegral i)
        paint = Finish (Color r g b (0.52*strength)) 0.3 0
    in ball paint center (0.022*strength)
  | (offset,r,g,b) <- [(0,1,0.45,0.11),(pi,0.15,0.62,1)]
  , i <- [1..9 :: Int] ]

-- Explicit light coordinates keep the direction, receiver bias and D32
-- attachment independent of the view used to photograph the sculpture.
data Lighting = Lighting
  { eyeAndCount :: Vec4
  , towardsSun :: Vec4
  , sunMatrix :: Mat4
  , depthMap :: Texture
  , lampTable :: Texture
  }

bindings :: Word32 -> LoopLimit -> Bindings Lighting (VertexShader,FragmentShader)
bindings rows limit = (,) defaultVertexShader <$> fragment
  where
    fragment = lighting rows limit <$> parameter eyeAndCount <*> parameter towardsSun
      <*> parameterMat4 sunMatrix <*> sampler depthMap <*> sampler lampTable

shadowSize :: Int
shadowSize = 2048

lighting :: Word32 -> LoopLimit -> UniformSlot -> UniformSlot -> Mat4Slot
         -> TextureSlot -> TextureSlot -> FragmentShader
lighting rows limit eyeSlot sunlight matrix depth table = FragmentShader $
  let eye = Uniform eyeSlot
      p = InterpolatedPosition
      view = S.unit (S.xyz eye - p)
      raw = S.unit InterpolatedNormal
      n = S.choose (Compare Greater (S.dot view raw) 0) raw (-raw)
      hit = S.Geometry p n view
      clip = MatrixVector (uniformMat4 matrix) (S.rgba (p + S.scale 0.008 n) 1)
      aperture = 1-S.smoothstep 0.74 0.96 (S.norm (S.xy clip))
      visibility = aperture * L.pcf3x3 depth (1/fromIntegral shadowSize) 0.00038 clip
      daylight = L.shadow visibility (S.Sun (S.xyz (Uniform sunlight)) (S.v3 5.6 3.3 1.45))
      edge = L.strip hit (S.v3 (-3) 2 (-3)) (S.v3 3 3 (-3)) (S.v3 1.65 5 7.2) 0.3
      deck = S.choose (Compare Less (S.y p) 0.4) (1-S.smoothstep 1 1.4 (S.norm uv)) 0
      rim = L.shadow (1-0.93*deck) edge
      ground = S.choose (Compare Less (S.y p) 0.01) 1 0
      uv = S.v2 (S.x p) (S.z p)
      grain = S.noise2 (S.scale 58 (uv + S.splat (S.y p)))
      flecks = S.smoothstep 0.955 0.995 grain * ground
      clay = S.xyz InterpolatedColor
      tint = S.mix clay (S.v3 0.52 0.34 0.12) flecks
      rough = S.x InterpolatedExtra + 0.12*(grain-0.5)
      metal = S.y InterpolatedExtra
      glaze = 0.72 - 0.45*metal - 0.59*ground
      coat = 0.17 + 0.1*grain + 0.15*ground
      paint = S.Surface tint rough metal (S.scale (S.w InterpolatedColor*6) clay)
      fixed = L.coatedShade hit paint glaze coat [daylight,rim,S.Ambient (S.v3 0.095 0.135 0.23)]
      moving = L.sumLights limit (CountFromFloat (S.w eye)) (L.pointTable table rows)
        (L.coatedLight hit paint glaze coat)
      reflected = S.reflect (-view) n
      -- A simple sky reflection and painted contact shadows fill the room.
      sky = S.mix (S.v3 0.03 0.045 0.06) (S.v3 0.33 0.56 0.7)
        (S.smoothstep (-0.2) 0.8 (S.y reflected))
      f0 = S.mix 0.04 clay metal
      bounce = sky * S.mix f0 1 (S.fresnel 0 (S.dot n view))
      contact = S.mix 1 (S.smoothstep 1.07 1.55 (S.norm uv) *
        (1-0.96*S.smoothstep 2.8 6 (S.norm uv))) ground
      foot = S.smoothstep 0.39 0.81 (S.norm (uv - S.v2 0.15 0.1))
      ambient = 1-0.81*deck*(1-foot)
  in S.rgba (S.scale (ambient*contact) (fixed + moving + bounce)) 1

-- Gather four bilinear samples before the separable blur so that glints
-- on a moving link survive the reduction to quarter size.
highlights :: (Int,Int) -> TextureSlot -> FragmentShader
highlights (w,h) slot = FragmentShader $
  let pixel = S.v2 (1/fromIntegral w) (1/fromIntegral h)
      tap i j = S.xyz (SampleAt slot (InterpolatedUV+pixel*S.v2 i j))
      samples = [tap i j | i <- [-0.5,0.5], j <- [-0.5,0.5]]
      bright value = S.clamp 0 6 (value-0.8)
  in S.rgba (sum (map bright samples)/4) 1

blur :: Vec2 -> TextureSlot -> FragmentShader
blur (Vec2 dx dy) slot = FragmentShader $
  let tap i =
        let step = S.scale (FloatLiteral (fromIntegral i)) (S.v2 (FloatLiteral dx) (FloatLiteral dy))
            value = S.xyz (SampleAt slot (InterpolatedUV+step))
        in S.scale (FloatLiteral (fromIntegral (8-abs i)/64)) value
  in S.rgba (sum (map tap [-7..7 :: Int])) 1

printImage :: TextureSlot -> TextureSlot -> FragmentShader
printImage image halo = FragmentShader $
  let sample slot = S.xyz (SampleAt slot InterpolatedUV)
      hdr = sample image + 0.19*sample halo
      radius = S.norm (InterpolatedUV-0.5)
      exposure = 1.04 - 0.66*S.smoothstep 0.15 0.74 radius
      display = S.filmic (S.scale exposure hdr) ** (1/2.2)
      grain = S.noise2 (S.xy FragmentCoordinates)
  in S.rgba (display + S.splat (0.023*(grain-0.5))) 1

data LayerName = Shadow | Light | Highlights | Streak | Glow deriving (Eq,Ord,Show)

data Cameras = Cameras Mat4 Mat4 Vec4
data Filters = Filters (Screen Texture) (Screen Texture) (Screen Texture) (Screen (Texture,Texture))

withFilters :: Renderer -> (Int,Int) -> (Filters -> IO a) -> IO a
withFilters r size@(w,h) use =
  withScreen r (highlights size <$> sampler id) $ \bright ->
  withScreen r (blur (Vec2 (4/fromIntegral w) 0) <$> sampler id) $ \horizontal ->
  withScreen r (blur (Vec2 0 (4/fromIntegral h)) <$> sampler id) $ \vertical ->
  withScreen r (printImage <$> sampler fst <*> sampler snd) $ \finish ->
    use (Filters bright horizontal vertical finish)

picture :: (Int,Int) -> Cameras -> Filters -> Mesh -> Program Lighting -> Texture -> Picture LayerName
picture size@(w,h) (Cameras camera lightVP eye) filters mesh paint lamps =
  let Filters bright horizontal vertical finish = filters
      reduced k = (1+div (w-1) k, 1+div (h-1) k)
      Vec3 sx sy sz = sun
      clear = Color 0 0 0 1
      cast = Frame clear (maybeToList (shadowCaster (WorldDraw mesh Nothing lightVP))) []
      draw depth =
        let inputs = Lighting eye (Vec4 sx sy sz 0) lightVP depth lamps
        in Frame clear [programDraw paint mesh camera inputs] []
  in Picture
    [ Layer Shadow RGBA8 (Fixed shadowSize shadowSize) (pure cast)
    , Layer Light RGBA16Float (Fixed (2*w) (2*h)) (draw <$> depthOf Shadow)
    , Layer Highlights RGBA16Float (Divide 2) (screen bright (reduced 2) <$> colorOf Light)
    , Layer Streak RGBA16Float (Divide 4) (screen horizontal (reduced 4) <$> colorOf Highlights)
    , Layer Glow RGBA16Float (Divide 4) (screen vertical (reduced 4) <$> colorOf Streak) ]
    (screen finish size <$> ((,) <$> colorOf Light <*> colorOf Glow))

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

-- | A series of stills shares the programs and transient images. Supply
-- finite times in seconds and an output path for each photograph.
render :: (Int,Int) -> [(Time,FilePath)] -> IO ()
render size@(w,h) shots = do
  let eye = Vec3 2.35 4.65 6.3
      Vec3 x y z = eye
      up = Vec3 0 1 0
      rows = fromIntegral (length (lights 0))
  view <- checked (lookAtMat4 eye (Vec3 0 1.24 0) up)
  lens <- checked (perspectiveMat4 0.585 (fromIntegral w/fromIntegral h) 0.1 60)
  fromSun <- checked (lookAtMat4 (G.times 2.35 sun) (Vec3 0 0 0) up)
  window <- checked (orthographicMat4 11 1 0.01 36)
  limit <- maybe (fail "Too many lamps") pure (loopLimit rows)
  let cameras = Cameras (multiplyMat4 lens view) (multiplyMat4 window fromSun)
        (Vec4 x y z (fromIntegral rows))
  withOffscreenRenderer $ \r ->
    withCompositor r $ \compositor ->
    withProgram r WorldDepth (bindings rows limit) $ \paint ->
    withFilters r size $ \filters ->
      forM_ shots $ \(time,path) -> do
        let phase = tau*(mod' time 12/12)
            lamps = lights phase
            pack (Lamp p intensity) = L.pointRow p intensity 0.18
            pixels = Lazy.toStrict (toLazyByteString (foldMap pack lamps))
            upload = createTextureFloat32 r Nearest RGBA32Float 2 (length lamps) pixels
            parts = rabbit phase ++ stand ++ pendants phase ++ clock phase ++ map bulb lamps ++ trails phase
        scene <- checked (G.combine parts)
        bracket (createMesh r scene) (destroyMesh r) $ \mesh ->
          bracket upload (destroyTexture r) $ \table -> do
            let shot = picture size cameras filters mesh paint table
            FramePixels width height rgba <- photograph compositor size shot
            image <- checked (rgbaImage width height rgba)
            BS.writeFile path (encodePng image)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [seconds,file] | Just t <- readMaybe seconds, not (isNaN t || isInfinite t) ->
      render (1280,960) [(t,file)]
    _ -> fail "Usage: cabal run beacon -- 3.2 lamps.png"
