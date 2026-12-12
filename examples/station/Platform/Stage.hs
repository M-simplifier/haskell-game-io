-- | Metres. +X along the rails and +Z from the track to the platform
-- in the rail frame. The camera looks down -Z in the world frame.
module Platform.Stage
  ( View(..), camera, shadowCamera, shadowResolution, reflection, lookingGlass, glassSlope, glassEnd, railPoint, along, up, sideways
  , Slots(..), filmBindings, eye, clock, wet, light, ray, uv, travel, moonTime
  , tau, add, sub, mul, unit, cross, mix, salt, smooth, clockColour, nearClip, farClip
  , Shape, quad, panel, box, strut, bar, ring, place, shift
  , colour, bulb, tint, iron, midnight, blue, bronze, gold, teal
  , upload, Enamel, coat, rigid, roll
  ) where

import Control.Exception (bracket)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT(..))
import GameIO.Animation qualified as A
import GameIO.Graphics
import GameIO.Graphics.Geometry qualified as G
import GameIO.Graphics.Geometry (cross, unit)
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

add, sub :: Vec3 -> Vec3 -> Vec3
add = G.plus
sub = G.minus

mul :: Float -> Vec3 -> Vec3
mul = G.times

tau :: Floating a => a
tau = 2*pi

smooth, mix :: Float -> Float -> Float -> Float
smooth a b f = k*k*(3-2*k) where k = min 1 (max 0 ((f-a)/(b-a)))
mix a b f = a + (b-a)*f

salt :: Int -> Float
salt n = let f = sin (fromIntegral n*95.831 + 87.547::Double) * 19734.576
         in realToFrac (f - fromIntegral (floor f :: Int))

along, up, sideways :: Vec3
along = unit (Vec3 0.51 0 (-1))
up = Vec3 0 1 0
sideways = along `cross` up

railPoint :: Vec3 -> Vec3
railPoint (Vec3 x y z) = mul x along `add` mul y up `add` mul z sideways

data View = View
  { matrix :: !Mat4
  , origin :: !Vec3
  , horizontal :: !Vec3
  , vertical :: !Vec3
  , forward :: !Vec3
  , extent :: !(Int,Int)
  , seconds :: !Float
  , wetness :: !Float
  , nose :: !Float
  , pulse :: !Float
  }

nearClip, farClip :: Fractional a => a
nearClip = 0.08
farClip = 180

camera :: (Int,Int) -> Float -> Float -> Float -> View
camera size@(w,h) t offset rain =
  View (proj `multiplyMat4` frame) from (mul (mag*aspect) right)
       (mul mag top) sight size t rain distance trainLight
  where
    phase = tau*t/24
    close = realToFrac (A.sample (realToFrac t) dolly)
    dolly = (-) <$> A.delay 4.2 (push 5.8) <*> A.delay 13.75 (push 5.25)
    push d = A.tween d A.smoothstep A.lerp 0 1
    aspect = fromIntegral (max 1 w) / fromIntegral (max 1 h)
    mag = tan ((20-4.6*close)*pi/180) * max 1 (1.55/aspect)
    from = Vec3 (offset*0.52 + 0.36*sin phase) (1.16 + 0.21*close - 0.06*sin (2*phase))
                (3.66 - 1.16*close + 0.1*sin phase)
    aim = Vec3 (-0.08 + 0.07*close) (0.94 + 0.36*close) 0
    sight = unit (aim `sub` from)
    right = unit (sight `cross` up)
    top = right `cross` sight
    proj = either (const identityMat4) id (perspectiveMat4 (2*atan mag) aspect nearClip farClip)
    frame = either (const identityMat4) id (lookAtMat4 from aim top)
    passing = if t < 11 then t-3.75 else t-14.75
    distance = 7 - 19*passing
    trainLight = (smooth (-0.85) 0 passing - smooth 2.7 3.5 passing)
        * (0.85 + 0.12*cos (distance*3.4) + 0.03*cos (distance*6.8))

-- Follow the most important light as the leading coach sweeps past.
-- A single orthographic cast keeps the shadow attached to moving shoes.
shadowResolution :: Num a => a
shadowResolution = 512

shadowCamera :: View -> (Vec3,Mat4)
shadowCamera v = (source,projection `multiplyMat4` view)
  where
    offset = pulse v * max (-1.45) (min 1.84 (nose v / 3.7))
    source = railPoint (Vec3 offset 3.13 (-3.7))
    projection = either (const identityMat4) id (orthographicMat4 4.4 1 0.1 10)
    view = either (const identityMat4) id (lookAtMat4 source (Vec3 0 0.41 0) up)

reflection :: View -> View
reflection v = v
  { matrix = matrix v `multiplyMat4` scaleMat4 (Vec3 1 (-1) 1)
  , origin = invert (origin v)
  , vertical = invert (vertical v)
  , horizontal = invert (horizontal v)
  , forward = invert (forward v)
  , extent = ((w+1) `div` 2, (h+1) `div` 2)
  }
  where
    invert (Vec3 x y z) = Vec3 x (-y) z
    (w,h) = extent v

glassSlope, glassEnd :: Float
glassSlope = 0.46
glassEnd = -0.65

-- Householder reflection in the pane. Camera rays and geometry receive
-- the same transform. The reflected station is seen in the frame of the
-- original lens, so projection onto the bevel needs only a screen sample.
lookingGlass :: View -> View
lookingGlass v = v
  { matrix = matrix v `multiplyMat4` mirror
  , origin = invert (origin v)
  , vertical = invert (vertical v)
  , horizontal = invert (horizontal v)
  , forward = invert (forward v)
  , extent = ((w+1) `div` 2, (h+1) `div` 2)
  }
  where
    (w,h) = extent v
    mirror = mat4FromColumns (basis (Vec3 1 0 0)) (basis up) (basis (Vec3 0 0 1)) (Vec4 0 0 0 1)
    basis p = pack (invert p) 0
    invert p@(Vec3 x _ z) =
      let k = 2*(x-glassSlope*z)/(1+glassSlope*glassSlope)
      in p `sub` Vec3 k 0 (-k*glassSlope)

pack :: Vec3 -> Float -> Vec4
pack (Vec3 x y z) = Vec4 x y z

-- Common projections for both shader stages and all camera passes.
data Slots = Slots
  { observer :: UniformSlot
  , acrossFilm :: UniformSlot
  , upFilm :: UniformSlot
  , lensAxis :: UniformSlot
  , alongLine :: UniformSlot
  , normalToLine :: UniformSlot
  , laterTime :: UniformSlot
  }

filmBindings :: P.Bindings View Slots
filmBindings = Slots
  <$> P.parameter (\v -> pack (origin v) (seconds v))
  <*> P.parameter (\v -> pack (horizontal v) (fromIntegral (fst (extent v))))
  <*> P.parameter (\v -> pack (vertical v) (fromIntegral (snd (extent v))))
  <*> P.parameter (\v -> pack (forward v) (wetness v))
  <*> P.parameter (\v -> pack along (nose v))
  <*> P.parameter (\v -> pack sideways (pulse v))
  <*> P.parameter (\v -> Vec4 0 0 0 (clockColour (seconds v)))

clockColour :: Float -> Float
clockColour t = smooth 4.27 6.36 t - smooth 15.27 17.36 t

clock, wet, light, travel, moonTime :: Slots -> S.Scalar l s
clock = S.w . Uniform . observer
wet = S.w . Uniform . lensAxis
travel = S.w . Uniform . alongLine
light = S.w . Uniform . normalToLine
moonTime = S.w . Uniform . laterTime

eye :: Slots -> Expr l s Vec3
eye = S.xyz . Uniform . observer

uv :: Slots -> S.F l Vec2
uv s = S.xy FragmentCoordinates / S.v2 (S.w (Uniform (acrossFilm s))) (S.w (Uniform (upFilm s)))

ray :: Slots -> S.F l Vec3
ray s = S.xyz (Uniform (lensAxis s))
    + S.scale (2*S.x (uv s)-1) (S.xyz (Uniform (acrossFilm s)))
    + S.scale (1-2*S.y (uv s)) (S.xyz (Uniform (upFilm s)))

-- Opaque pigment carries a specular weight; a negative weight is a lamp.
colour, bulb :: Float -> Float -> Float -> Color
colour r g b = Color r g b 0.5
bulb r g b = Color r g b (-1)

tint :: Float -> Color -> Color
tint k (Color r g b a) = Color (k*r) (k*g) (k*b) a

iron, midnight, blue, bronze, gold, teal :: Color
iron = colour 0.06 0.115 0.17
midnight = colour 0.026 0.048 0.087
blue = colour 0.15 0.31 0.42
bronze = colour 0.47 0.276 0.127
gold = bulb 2.65 1.43 0.53
teal = bulb 0.41 1.35 1.84

data Face = Face !Color !Vec3 !Vec3 !Vec3 !Vec3
type Shape = [Face]

quad :: Color -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> Shape
quad c a b d e = [Face c a b d e]

place :: (Vec3 -> Vec3) -> Shape -> Shape
place f = map (\(Face c a b d e) -> Face c (f a) (f b) (f d) (f e))

shift :: Vec3 -> Shape -> Shape
shift = place . add

panel :: Color -> Vec3 -> Vec3 -> Vec3 -> Shape
panel c p x y = let a = p `sub` mul 0.5 (x `add` y)
                in quad c a (a `add` x) (a `add` x `add` y) (a `add` y)

prism :: Color -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> Shape
prism c p x y z = sides x y z ++ sides y z x ++ sides z x y
  where
    sides a b n = panel c (p `add` mul 0.5 n) a b ++ panel c (p `sub` mul 0.5 n) b a

box :: Color -> Vec3 -> Vec3 -> Shape
box c p (Vec3 sx sy sz) = prism c p (Vec3 sx 0 0) (Vec3 0 sy 0) (Vec3 0 0 sz)

strut :: Color -> Float -> Float -> Vec3 -> Vec3 -> Shape
strut c width depth a b = prism c (mul 0.5 (a `add` b)) d (mul width u) (mul depth v)
  where
    d@(Vec3 x _ z) = b `sub` a
    u = unit (d `cross` if abs x+abs z < 1e-4 then Vec3 0 0 1 else up)
    v = unit (d `cross` u)

bar :: Color -> Float -> Vec3 -> Vec3 -> Shape
bar c r = strut c r r

-- A turned profile around +Z. The two radii and depths can differ.
ring :: Int -> Color -> (Float,Float) -> (Float,Float) -> Shape
ring n c a b = concat
  [quad c (p i a) (p i b) (p (i+1) b) (p (i+1) a) | i <- [0..n-1]]
  where
    p i (r,z) = let angle = fromIntegral i * tau / fromIntegral n
                in Vec3 (r*sin angle) (r*cos angle) z

upload :: Renderer -> Shape -> ContT a IO Mesh
upload r faces = do
  mesh <- either (liftIO . fail . show) pure (meshData verts indices)
  ContT (bracket (createMesh r mesh) (destroyMesh r))
  where
    verts = concatMap corners faces
    corners (Face pigment a b c d) =
      let normal = unit ((b `sub` a) `cross` (d `sub` a))
          vertex p u v = VertexWithNormal p (Vec2 u v) pigment normal
      in [vertex a 0 0,vertex b 1 0,vertex c 1 1,vertex d 0 1]
    indices = concat [[i,i+1,i+2,i,i+2,i+3] | k <- [0..length faces-1], let i = 4*fromIntegral k]

data Motion = Stationary | Passing
data Pose = Pose View Mat4 Motion
type Enamel = P.Program Pose

-- The model matrix and the carriage flag can move in the uniform buffer
-- without changing any of the material expressions that read them.
coat :: Renderer -> (Slots -> UniformSlot -> FragmentShader) -> ContT a IO Enamel
coat r pigment = ContT (P.withProgram r WorldDepth program)
  where
    program = (\model slots flag -> (toWorld model, pigment slots flag))
          <$> P.parameterMat4 (\(Pose _ m _) -> m)
          <*> P.mapInputs (\(Pose v _ _) -> v) filmBindings
          <*> P.parameter (\(Pose _ _ motion) -> case motion of
                 Stationary -> Vec4 0 0 0 0
                 Passing -> Vec4 1 0 0 0)

rigid :: View -> Enamel -> Mesh -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> WorldDraw
rigid = transform Stationary

roll :: View -> Enamel -> Mesh -> Float -> WorldDraw
roll v m geometry x = transform Passing v m geometry along up sideways (railPoint (Vec3 x 0 (-3.52)))

transform :: Motion -> View -> Enamel -> Mesh -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> WorldDraw
transform motion v m geometry x y z p =
  P.programDraw m geometry (matrix v) (Pose v model motion)
  where model = mat4FromColumns (pack x 0) (pack y 0) (pack z 0) (pack p 1)

toWorld :: P.Mat4Slot -> VertexShader
toWorld model = SurfaceVertexShader $
  letVertex (P.uniformMat4 model) $ \pose ->
  letVertex (MatrixVector pose (Homogeneous VertexPosition)) $ \p ->
  let n = S.xyz (MatrixVector pose (S.rgba VertexNormal 0))
  in VertexOutputs (Transform p) VertexUV VertexColor (S.xyz p) n
       VertexPosition VertexNormal VertexExtra
