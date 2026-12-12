module Tidal.Core
  ( View, viewAt, mirror, film, fromSea, matrix, uniforms, inputs, nearClip, farClip
  , eye, clock, ray, sun, uv, screen, white, position, rollPitchYaw
  , plus, minus, times, unit, cross, lerp, smooth, salt, turn, point
  , Patch, grid, vertex, oval, tube, retire, upload, paint, draw
  ) where

import Control.Exception (bracket)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT (..))
import Data.List (mapAccumL)
import Data.Word (Word32)
import Flight
import GameIO.Graphics
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S

plus, minus, cross :: Vec3 -> Vec3 -> Vec3
plus (Vec3 a b c) (Vec3 x y z) = Vec3 (a+x) (b+y) (c+z)
minus a b = plus a (times (-1) b)
cross (Vec3 a b c) (Vec3 x y z) = Vec3 (b*z-c*y) (c*x-a*z) (a*y-b*x)

times :: Float -> Vec3 -> Vec3
times f (Vec3 x y z) = Vec3 (x*f) (y*f) (z*f)

unit :: Vec3 -> Vec3
unit (Vec3 x y z) = times (1 / sqrt (max 1e-16 (x*x+y*y+z*z))) (Vec3 x y z)

lerp :: Float -> Float -> Float -> Float
lerp a b t = a + (b-a)*t

smooth :: Float -> Float -> Float -> Float
smooth a b t = let q = min 1 (max 0 ((t-a)/(b-a))) in q*q*(3-2*q)

salt :: Int -> Float
salt i = let u = sin (fromIntegral i * 39.7681 + 77.56 :: Double) * 43758.5453
         in realToFrac (u - fromIntegral (floor u :: Int))

turn :: Floating a => a
turn = 2*pi

point :: Mat4 -> Vec3 -> Vec3
point m (Vec3 x y z) = case transformVec4 m (Vec4 x y z 1) of
  Vec4 a b c _ -> Vec3 a b c

rollPitchYaw :: Float -> Float -> Float -> Mat4
rollPitchYaw bank pitch yaw = rotateYMat4 (-yaw) `multiplyMat4` (rx `multiplyMat4` rz)
  where
    (s,c) = (sin pitch, cos pitch)
    (r,d) = (sin bank, cos bank)
    rx = mat4FromColumns (Vec4 1 0 0 0) (Vec4 0 c s 0) (Vec4 0 (-s) c 0) (Vec4 0 0 0 1)
    rz = mat4FromColumns (Vec4 d (-r) 0 0) (Vec4 r d 0 0) (Vec4 0 0 1 0) (Vec4 0 0 0 1)

position :: Shot -> Vec3
position shot = Vec3 (shotX shot) (shotY shot) (shotZ shot)

nearClip, farClip :: Fractional a => a
nearClip = 0.08
farClip = 900

data View = View
  { matrix :: !Mat4
  , camera :: !Vec3
  , horizontal :: !Vec3
  , vertical :: !Vec3
  , forward :: !Vec3
  , film :: !(Int, Int)
  , instant :: !Shot
  }

fromSea :: View -> Bool
fromSea v = case camera v of Vec3 _ _ z -> z >= 0

-- The look-back is a physical move around the flier. In particular the
-- camera and the flier cross the boundary between the two skies separately.
viewAt :: (Int, Int) -> Shot -> View
viewAt size@(width, height) shot =
    View (multiplyMat4 projection view) origin (times (scale*aspect) right)
      (times scale up) sight size shot
  where
    t = shotSeconds shot
    exitTurn = smooth 13.25 15 t
    rush = smooth 6 9.8 t * (1 - smooth 10.55 12.7 t)
    crest = smooth 0 3.7 t * (1 - smooth 5.7 7 t)
    heading = 0.08 + 0.066 * shotVx shot - 0.09 * sin (t*0.67)
    reveal = 0.29 * (1-smooth 0.48 2.25 t)
    (yaw0, rise0, distance, lens) = case shotLens shot of
      Chase -> (lerp (heading-reveal) pi exitTurn, 0.157 + 0.03*crest + 0.51*sin (pi*exitTurn)**2,
                7.7 - 1.15*crest + 0.75*rush, 0.94 + 0.26*rush)
      Follow -> (heading, 0.23, 7.9, 1.04)
      Reverse -> (pi, 0.18, 7.3, 1.02)
      Side -> (pi/2 - 0.23, 0.34, 8.1, 0.96)
      Orbit -> (t*0.59-1.1, 0.36 + 0.2*sin (0.83*t), 9.5, 0.84)
    yaw = yaw0 + shotYawTrim shot
    rise = max (-0.6) (min 1.20 (rise0 - shotPitchTrim shot))
    fov = max 0.40 (min 1.6 (lens / max 0.1 (shotZoom shot)))
    scale = tan (fov * 0.5)
    aspect = fromIntegral (max 1 width) / fromIntegral (max 1 height)
    offset = times distance (Vec3 (-sin yaw*cos rise) (sin rise) (cos yaw*cos rise))
    Vec3 x y z = position shot `plus` offset
    origin = Vec3 x (max (-8.9) y) z
    lift = case shotLens shot of
      Side -> 0.12
      Orbit -> 0.19
      Chase -> 0.31-0.11*rush-0.13*sin (pi*exitTurn)**2
      _ -> 0.31-0.11*rush
    aim = position shot `plus` Vec3 0 (distance*scale*lift) 0
    sight = unit (aim `minus` origin)
    lateral = unit (sight `cross` Vec3 0 1 0)
    tilt = 0.19 * shotBank shot * cos yaw + 0.046 * sin (0.79*t) * rush
    right = times (cos tilt) lateral `plus` times (-sin tilt) (lateral `cross` sight)
    up = right `cross` sight
    view = either (const identityMat4) id (lookAtMat4 origin aim up)
    projection = either (const identityMat4) id (perspectiveMat4 fov aspect nearClip farClip)

mirror :: View -> View
mirror v = v
  { matrix = matrix v `multiplyMat4` reflection
  , camera = point reflection (camera v)
  , horizontal = flipY (horizontal v)
  , vertical = flipY (vertical v)
  , forward = flipY (forward v)
  , film = ((w+1) `div` 2, (h+1) `div` 2)
  }
  where
    (w,h) = film v
    reflection = translateMat4 (Vec3 0 (-20) 0) `multiplyMat4` scaleMat4 (Vec3 1 (-1) 1)
    flipY (Vec3 x y z) = Vec3 x (-y) z

uniforms :: View -> [Vec4]
uniforms view =
  [ packed (camera view) (shotSeconds shot)
  , packed (horizontal view) (fromIntegral w)
  , packed (vertical view) (fromIntegral h)
  , packed (forward view) (shotBank shot)
  , packed (position shot) (if fromSea view then 1 else -1)
  ]
  where
    packed (Vec3 x y z) = Vec4 x y z
    shot = instant view
    (w,h) = film view

inputs :: View -> [Texture] -> [Vec4] -> ShaderInputs
inputs view textures extra = ShaderInputs (zip [Texture0 .. Texture3] textures) (uniforms view ++ extra)

clock :: S.Scalar l s
clock = S.w (S.uniform 0)

eye :: Expr l s Vec3
eye = S.xyz (S.uniform 0)

sun :: Expr l s Vec3
sun = S.unit (S.v3 0.48 0.19 (-1))

uv :: S.F l Vec2
uv = S.xy FragmentCoordinates / S.v2 (S.w (S.uniform 1)) (S.w (S.uniform 2))

ray :: S.F l Vec3
ray = S.xyz (S.uniform 3)
    + S.scale (S.x uv * 2 - 1) (S.xyz (S.uniform 1))
    + S.scale (1 - S.y uv * 2) (S.xyz (S.uniform 2))

white :: Color
white = Color 1 1 1 1

screen :: (Int, Int) -> [Vertex]
screen (w,h) = [corner 0 0, corner 1 0, corner 1 1, corner 0 0, corner 1 1, corner 0 1]
  where corner x y = Vertex (x * fromIntegral w) (y * fromIntegral h) 0 x y white

data Patch = Patch ![Vertex] ![Word32]

grid :: Int -> Int -> (Float -> Float -> Vertex) -> Patch
grid m n f = Patch vertices indices
  where
    vertices = [f (fromIntegral i / fromIntegral m) (fromIntegral j / fromIntegral n)
               | j <- [0..n], i <- [0..m]]
    indices = [a | j <- [0..n-1], i <- [0..m-1]
                 , let p = fromIntegral (j*(m+1) + i)
                       q = p + fromIntegral m + 1
                 , a <- [p, p+1, q, q, p+1, q+1]]

vertex :: Vec3 -> Vec3 -> Color -> Float -> Float -> Vertex
vertex p normal color u v = VertexWithNormal p (Vec2 u v) color normal

oval :: Int -> Int -> Vec3 -> Vec3 -> Color -> Patch
oval m n origin (Vec3 a b c) color = grid m n $ \u v ->
  let p = u * turn
      t = pi * (v - 0.5)
      x = cos t * cos p
      y = sin t
      z = cos t * sin p
  in vertex (origin `plus` Vec3 (a*x) (b*y) (c*z))
       (unit (Vec3 (x/a) (y/b) (z/c))) color u v

-- A sweep over a centreline. Choose a reference transversal to the tangent.
tube :: Int -> Int -> Vec3 -> (Float -> Vec3) -> (Float -> Float) -> Color -> Patch
tube m n reference path radius color = grid m n $ \u v ->
  let tangent = unit (path (min 1 (u+0.001)) `minus` path (max 0 (u-0.001)))
      side = unit (tangent `cross` reference)
      normal = times (cos (v*turn)) side `plus` times (sin (v*turn)) (side `cross` tangent)
  in vertex (path u `plus` times (radius u) normal) normal color u v

retire :: IO value -> (value -> IO ()) -> ContT a IO value
retire acquire release = ContT (bracket acquire release)

upload :: Renderer -> [Patch] -> ContT a IO Mesh
upload renderer patches = do
  mesh <- either (liftIO . fail . show) pure (meshData (concat vertices) (concat indices))
  retire (createMesh renderer mesh) (destroyMesh renderer)
  where
    (vertices, indices) = unzip (snd (mapAccumL offset 0 patches))
    offset first (Patch vs is) = (first + fromIntegral (length vs), (vs, map (+first) is))

paint :: Renderer -> PipelineMode -> VertexShader -> FragmentShader -> ContT a IO Material
paint r mode vert frag = retire (createMaterial r (MaterialConfig mode vert frag)) (destroyMaterial r)

draw :: View -> Mesh -> Material -> WorldDraw
draw view mesh material = WorldDrawWith mesh material (inputs view [] []) (matrix view)
