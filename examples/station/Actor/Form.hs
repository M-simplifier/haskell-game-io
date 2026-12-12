-- | Tailoring and portraiture use centimetres. Conversion to world metres
-- happens in the actor's root transform.
module Actor.Form
  ( Patch, translatePatch, upload, grid, surface, solid, oval, sweep, line, bezier
  , plus, minus, cross, dot, unit, times, norm, between, blend, smooth, tau
  , Finish(..), swatch, finishCode, paint, tint, ink, skin, gold, hair, enamel
  ) where

import Control.Exception (bracket)
import GameIO.Graphics
import GameIO.Graphics.Geometry
  ( Patch, between, combine, cross, dot, grid, mapVertices, minus, norm, plus, times, unit )

blend, smooth :: Float -> Float -> Float -> Float
blend a b t = a+(b-a)*t
smooth a b t = let x = min 1 (max 0 ((t-a)/(b-a))) in x*x*(3-2*x)

bezier :: Vec3 -> Vec3 -> Vec3 -> Vec3 -> Float -> Vec3
bezier a b c d t = times (s*s*s) a `plus` times (3*t*s*s) b
                     `plus` times (3*t*t*s) c `plus` times (t*t*t) d
  where s = 1-t

tau :: Float
tau = 2*pi

-- Alpha is the surface family, never opacity. Every patch belongs to a single
-- family. The film shader returns opaque pixels.
data Finish = Wool | Complexion | Liner | Tresses | Brass | Lacquer
            | Cornea | Fingertip | Knit | Lips | Pendant
  deriving (Enum)

finishCode :: Finish -> Float
finishCode = fromIntegral . fromEnum

swatch :: Finish -> Float -> Float -> Float -> Color
swatch finish r g b = Color r g b (finishCode finish)

paint, ink, skin, gold, hair, enamel :: Color
paint = swatch Wool 0.68 0.54 0.39
skin = swatch Complexion 0.97 0.745 0.61
ink = swatch Liner 0.065 0.029 0.072
hair = swatch Tresses 0.085 0.087 0.16
gold = swatch Brass 0.94 0.57 0.21
enamel = swatch Lacquer 0.98 0.17 0.13

tint :: Float -> Color -> Color
tint t (Color r g b k) = Color (r*t) (g*t) (b*t) k

translatePatch :: Vec3 -> Patch -> Patch
translatePatch d = mapVertices move
  where
    move v = let (p,uv,c,n) = vertexValues v
             in VertexWithDetails (p `plus` d) uv c n (vertexExtra v)

upload :: Renderer -> [Patch] -> (Mesh -> IO a) -> IO a
upload r patches use = do
  shape <- either (fail . show) pure (combine patches)
  bracket (createMesh r shape) (destroyMesh r) use

surface :: Int -> Int -> (Float -> Float -> Vec3) -> (Float -> Float -> Color)
        -> (Float -> Float -> Vec2) -> Patch
surface m n path colour motion = grid m n $ \u v ->
  let du = path (min 1 (u+step)) v `minus` path (max 0 (u-step)) v
      dv = path u (min 1 (v+step)) `minus` path u (max 0 (v-step))
      step = 0.0005
  in VertexWithDetails (path u v) (Vec2 u v) (colour u v) (unit (dv `cross` du)) (motion u v)

solid :: Int -> Int -> Color -> (Float -> Float -> Vec3) -> Patch
solid m n c f = surface m n f (\_ _ -> c) (\_ _ -> Vec2 0 0)

oval :: Vec3 -> Vec3 -> Color -> Patch
oval p (Vec3 a b c) colour = grid 18 12 $ \u v ->
  let h = pi*(v-0.5)
      x = cos h*cos (tau*u)
      y = sin h
      z = cos h*sin (tau*u)
  in VertexWithNormal (p `plus` Vec3 (a*x) (b*y) (c*z))
       (Vec2 u v) colour (unit (Vec3 (x/a) (y/b) (z/c)))

-- | Sweep an ellipse along a seam. The first radius is measured along the
-- reference, projected onto the plane perpendicular to the tangent.
sweep :: Int -> Int -> Vec3 -> (Float -> Vec3) -> (Float -> (Float,Float))
      -> (Float -> Float -> Color) -> (Float -> Vec2) -> Patch
sweep m n reference centre radius colour movement = grid m n $ \u v ->
  let along = unit (centre (min 1 (u+0.001)) `minus` centre (max 0 (u-0.001)))
      side = unit (along `cross` reference)
      across = side `cross` along
      (a,b) = radius u
      x = cos (tau*v)
      y = sin (tau*v)
      offset i j = times (x*i) across `plus` times (y*j) side
      p = centre u `plus` offset a b
  in VertexWithDetails p (Vec2 u v) (colour u v) (unit (offset b a)) (movement u)

line :: Color -> Float -> (Float -> Vec3) -> Patch
line c r path = sweep 14 6 ref path (\_ -> (r,r)) (\_ _ -> c) (const (Vec2 0 0))
  where
    ref = if abs (dot (unit (path 1 `minus` path 0)) (Vec3 0 0 1)) < 0.84
          then Vec3 0 0 1 else Vec3 0 1 0
