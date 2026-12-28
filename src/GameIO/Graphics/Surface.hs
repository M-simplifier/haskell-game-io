{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Stage-polymorphic material math. Import qualified alongside
-- "GameIO.Graphics.Shader" to keep short swizzles local to shader code.
module GameIO.Graphics.Surface
  ( F, V, Scalar
  , projectPosition
  , v2, v3, v4, rgba, x, y, z, w, xy, xyz, HasZ, splat
  , uniform, scale, dot, norm, unit, reflect, mix, clamp, saturate
  , minE, maxE, smoothstep, fract, floorE, atan2E, fwidth, choose, branch
  , noise2, phaseHG, fresnel, filmic
  , Surface(..), surface, Geometry(..), geometry, Light(..), shade, reflectedLight
  , Transfer(..), through, veil, medium, glass
  , Distance, disk, roundedBox, union, intersection, subtractShape, coverage
  ) where

import Data.Word (Word32)
import GameIO.Graphics.Plan (Vec2, Vec3, Vec4, perspectiveMat4)
import GameIO.Graphics.Shader

type F l a = Expr l 'FragmentStage a
type V l a = Expr l 'VertexStage a
type Scalar l s = Expr l s Float

-- | Project a world point using the draw's view-projection matrix. Supply
-- the near and far planes of 'perspectiveMat4', the eye in world space,
-- then the point in the same coordinates. Apply model transforms first.
--
-- Subtract the eye before rotation. Deriving clip Z from the same W used
-- for division avoids losing the small depth difference in two large
-- world-space dot products. This cannot recover bits lost in the inputs.
-- An orthographic draw, a point on the eye plane or invalid clip settings
-- use the ordinary transform. Custom depth mappings need their own shader.
projectPosition :: Float -> Float -> V l Vec3 -> V l Vec3 -> V l Vec4
projectPosition near far eye point =
  case perspectiveMat4 (pi/2) 1 near far of
    Left _ -> ordinary
    Right _ -> letExpr (point - eye) $ \offset ->
      letExpr (Transform (rgba offset 0)) $ \direction ->
        let distance = w direction
            depth = (distance - FloatLiteral near) * FloatLiteral (far / (far - near))
        in choose (Compare EqualF distance 0) ordinary
             (v4 (x direction) (y direction) depth distance)
  where
    ordinary = Transform (Homogeneous point)

v2 :: Scalar l s -> Scalar l s -> Expr l s Vec2
v2 = MakeVec2

v3 :: Scalar l s -> Scalar l s -> Scalar l s -> Expr l s Vec3
v3 = MakeVec3

v4 :: Scalar l s -> Scalar l s -> Scalar l s -> Scalar l s -> Expr l s Vec4
v4 = MakeVec4

rgba :: Expr l s Vec3 -> Scalar l s -> Expr l s Vec4
rgba rgb = v4 (x rgb) (y rgb) (z rgb)

x, y :: forall l s a. VectorValue a => Expr l s a -> Scalar l s
x = Component $ case (vectorShape :: VectorShape a) of
  Vector2 -> X2
  Vector3 -> X3
  Vector4 -> X4
y = Component $ case (vectorShape :: VectorShape a) of
  Vector2 -> Y2
  Vector3 -> Y3
  Vector4 -> Y4

-- | A third component exists for Vec3 and Vec4 only.
class VectorValue a => HasZ a where
  z :: Expr l s a -> Scalar l s

instance HasZ Vec3 where z = Component Z3
instance HasZ Vec4 where z = Component Z4

w :: Expr l s Vec4 -> Scalar l s
w = Component W4

xy :: VectorValue a => Expr l s a -> Expr l s Vec2
xy q = v2 (x q) (y q)

xyz :: Expr l s Vec4 -> Expr l s Vec3
xyz q = v3 (x q) (y q) (z q)

-- | An optional parameter. Out-of-range slots read as zero. Use 'uniformSlot'
-- and 'Uniform' for required parameters checked when preparing the material.
uniform :: Word32 -> Expr l s Vec4
uniform index = maybe 0 Uniform (uniformSlot index)

scale :: VectorValue a => Scalar l s -> Expr l s a -> Expr l s a
scale k q = ScaleVector vectorShape q k

dot :: VectorValue a => Expr l s a -> Expr l s a -> Scalar l s
dot = Dot vectorShape

norm :: VectorValue a => Expr l s a -> Scalar l s
norm = Length vectorShape

-- | Keep zero vectors zero and attenuate inputs shorter than 1e-10.
unit :: VectorValue a => Expr l s a -> Expr l s a
unit q = scale (FloatUnary Float1 InverseSqrt (maxE 1e-20 (dot q q))) q

-- | Incoming direction (toward the surface) and unit surface normal.
reflect :: VectorValue a => Expr l s a -> Expr l s a -> Expr l s a
reflect incoming normal = incoming - scale (2 * dot incoming normal) normal

mix :: FloatValue a => Expr l s a -> Expr l s a -> Scalar l s -> Expr l s a
mix a b t = FloatTernary floatShape Mix a b (splat t)

clamp :: FloatValue a => Expr l s a -> Expr l s a -> Expr l s a -> Expr l s a
clamp lo hi a = FloatTernary floatShape Clamp a lo hi

saturate :: FloatValue a => Expr l s a -> Expr l s a
saturate = clamp 0 1

minE, maxE, atan2E :: FloatValue a => Expr l s a -> Expr l s a -> Expr l s a
minE = FloatBinary floatShape Minimum
maxE = FloatBinary floatShape Maximum
atan2E = FloatBinary floatShape Atan2

-- | Smooth Hermite interpolation. Each lower edge must precede its upper edge.
smoothstep :: FloatValue a => Expr l s a -> Expr l s a -> Expr l s a -> Expr l s a
smoothstep = FloatTernary floatShape Smoothstep

floorE, fract :: FloatValue a => Expr l s a -> Expr l s a
floorE = FloatUnary floatShape FloorF
fract = FloatUnary floatShape Fract

-- | Fine derivatives require uniform control flow across the fragment quad.
fwidth :: FloatValue a => F l a -> F l a
fwidth a = abs (Derivative ScreenX floatShape a) + abs (Derivative ScreenY floatShape a)

-- | Both operands execute. Useful for cheap blends and derivatives.
choose :: FloatValue a => Expr l s Bool -> Expr l s a -> Expr l s a -> Expr l s a
choose = Select floatShape

-- | Structured control flow. Only the selected body executes.
branch :: FloatValue a => Expr l s Bool -> Expr l s a -> Expr l s a -> Expr l s a
branch = If floatShape

-- | Cubic value noise. A word hash avoids the cross-device drift that a
-- sine-based hash can amplify. Lattice coordinates must fit signed int32.
noise2 :: Expr l s Vec2 -> Scalar l s
noise2 p =
  let cell = floorE p
      t = smoothstep 0 1 (fract p)
      corner i j = lattice (x cell + i) (y cell + j)
      row j = mix (corner 0 j) (corner 1 j) (x t)
  in mix (row 0) (row 1) (y t)
  where
    lattice a b =
      let mul k u = UnsignedBinary MultiplyU u (UnsignedLiteral k)
          scramble n u = UnsignedBinary Xor u (UnsignedBinary RightShift u (UnsignedLiteral n))
          hash = UnsignedBinary Xor (mul 0x9e3779b1 (SignedBits a)) (mul 0x85ebca77 (SignedBits b))
          salted = UnsignedBinary Xor hash (UnsignedLiteral 0x632be5ab)
          bits = scramble 16 (mul 0x846ca68b (scramble 15 (mul 0x7feb352d (scramble 16 salted))))
      in UnsignedFloat (UnsignedBinary RightShift bits (UnsignedLiteral 8)) / 16777216

-- | Henyey-Greenstein per steradian. Positive asymmetry concentrates energy
-- at cosine 1, looking along the camera ray toward a distant light.
phaseHG :: Scalar l s -> Scalar l s -> Scalar l s
phaseHG asymmetry cosine =
  let g = clamp (-0.99) 0.99 asymmetry
      d = 1 + g*g - 2*g*clamp (-1) 1 cosine
  in (1 - g*g) / (4*pi*d*sqrt d)

-- | Schlick reflectance at the given view angle.
fresnel :: Scalar l s -> Scalar l s -> Scalar l s
fresnel f0 cosine = mix f0 1 (pow5 (1 - saturate cosine))

pow5 :: Scalar l s -> Scalar l s
pow5 a = let b = a*a in b*b*a

-- | Narkowicz's filmic fit, linear RGB in and out. Apply exposure first
-- and the display transfer function once, at final output.
filmic :: Expr l s Vec3 -> Expr l s Vec3
filmic radiance = let a = maxE 0 radiance
  in saturate ((a * (2.51*a + 0.03)) / (a * (2.43*a + 0.59) + 0.14))

-- | All fields may come from textures, uniforms or other shader expressions.
-- RGB values are linear. Roughness is perceptual, not the GGX alpha.
data Surface l = Surface
  { baseColor :: F l Vec3
  , roughness :: F l Float
  , metallic :: F l Float
  , emission :: F l Vec3
  }

surface :: F l Vec3 -> Surface l
surface color = Surface color 0.5 0 0

data Geometry l = Geometry
  { position :: F l Vec3
  , normal :: F l Vec3
  , towardEye :: F l Vec3
  }

-- | Use with a vertex program that exports world-space position and normal.
geometry :: F l Vec3 -> Geometry l
geometry eye = Geometry InterpolatedPosition InterpolatedNormal (eye - InterpolatedPosition)

data Light l
  = Sun (F l Vec3) (F l Vec3) -- ^ Direction toward light, normal-incidence irradiance.
  | PointLight (F l Vec3) (F l Vec3) (F l Float) -- ^ Position, intensity, minimum attenuation radius.
  | Ambient (F l Vec3) -- ^ Diffuse irradiance after hemisphere integration.

-- | Single-scattering GGX with height-correlated Smith visibility, Schlick
-- Fresnel and a Lambert diffuse lobe. Light count is a Haskell specialization
-- choice. Drive each light's values through uniforms for animation.
shade :: Geometry l -> Surface l -> [Light l] -> F l Vec3
shade hit material lights = emission material + sum (map (reflectedLight hit material) lights)

-- | The contribution of one light, excluding 'emission'. Use this when
-- accumulating lights in a shader loop or applying a per-light mask.
reflectedLight :: Geometry l -> Surface l -> Light l -> F l Vec3
reflectedLight hit material = illuminate
  where
    n = unit (normal hit)
    view = unit (towardEye hit)
    nv = saturate (dot n view)
    color = saturate (baseColor material)
    metal = saturate (metallic material)
    diffuse = scale ((1 - metal) / pi) color
    specular = mix 0.04 color metal
    r = clamp 0.05 1 (roughness material)
    alpha2 = (r*r) * (r*r)
    smith u = sqrt (alpha2 + (1 - alpha2)*u*u)
    illuminate (Ambient irradiance) = diffuse * irradiance
    illuminate (Sun direction irradiance) = direct (unit direction) irradiance
    illuminate (PointLight source intensity radius) =
      let delta = source - position hit
          distance2 = maxE (maxE 1e-8 (radius*radius)) (dot delta delta)
      in direct (unit delta) (scale (recip distance2) intensity)
    direct light irradiance =
      let halfVector = unit (light + view)
          nl = saturate (dot n light)
          nh = saturate (dot n halfVector)
          vh = saturate (dot view halfVector)
          f = mix specular 1 (pow5 (1 - vh))
          denominator = (1 - nh*nh) + alpha2*nh*nh
          distribution = alpha2 / (pi*denominator*denominator)
          visibility = 0.5 / maxE 1e-7 (nv*smith nl + nl*smith nv)
          response = (1 - f)*diffuse + scale (distribution*visibility) f
      in choose (Compare Greater nv 0) (scale nl (response * irradiance)) 0

-- | A segment maps incident light L to emitted + transmitted * L.
-- Compose front to back. Real-valued composition is associative with
-- transparent black as identity, subject to rounding in Float.
data Transfer l s = Transfer
  { emitted :: Expr l s Vec3
  , transmitted :: Expr l s Vec3
  }

instance Semigroup (Transfer l s) where
  front <> back = Transfer (through front (emitted back)) (transmitted front * transmitted back)

instance Monoid (Transfer l s) where
  mempty = Transfer 0 1

through :: Transfer l s -> Expr l s Vec3 -> Expr l s Vec3
through segment background = emitted segment + transmitted segment * background

-- | A straight linear RGB layer with scalar opacity, premultiplied here.
veil :: Expr l s Vec3 -> Scalar l s -> Transfer l s
veil tint opacity =
  let a = saturate opacity in Transfer (scale a tint) (splat (1-a))

-- | Beer-Lambert extinction per world unit, asymptotic source color and
-- path length. A zero source gives pure absorption.
medium :: Expr l s Vec3 -> Expr l s Vec3 -> Scalar l s -> Transfer l s
medium extinction source distance =
  let t = exp (scale (negate (maxE 0 distance)) (maxE 0 extinction))
  in Transfer ((1 - t) * source) t

-- | Surface reflection over the light that continues down a refracted ray.
-- Pass 'through' the sample from that ray. This function models a single
-- interface. Total internal reflection requires a separate decision.
glass :: Scalar l s -> Scalar l s -> Expr l s Vec3 -> Transfer l s
glass f0 cosine reflected = veil reflected (fresnel f0 cosine)

-- | A signed distance in a common planar coordinate system. Negative inside.
type Distance l s = Expr l s Vec2 -> Scalar l s

disk :: Scalar l s -> Distance l s
disk radius p = norm p - radius

roundedBox :: Expr l s Vec2 -> Scalar l s -> Distance l s
roundedBox halfSize radius p =
  let size = maxE 0 halfSize
      r = clamp 0 (minE (x size) (y size)) radius
      q = abs p - size + splat r
  in norm (maxE 0 q) + minE 0 (maxE (x q) (y q)) - r

union, intersection, subtractShape :: Distance l s -> Distance l s -> Distance l s
union a b p = minE (a p) (b p)
intersection a b p = maxE (a p) (b p)
subtractShape a b p = maxE (a p) (negate (b p))

-- | Filter a field over approximately one screen pixel. Compute outside
-- divergent branches so every derivative lane participates.
coverage :: F l Float -> F l Float
coverage distance = saturate (0.5 - distance / maxE 1e-7 (fwidth distance))
