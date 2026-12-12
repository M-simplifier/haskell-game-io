-- | Fragment lighting in linear RGB. Keep positions, normals, directions
-- and radii in one coordinate system. See @docs/lighting.md@ for complete
-- material and shadow-pass examples.
module GameIO.Graphics.Lighting
  ( coatedShade, coatedLight
  , Cone(..), spot, strip
  , sumLights, pointTable, pointRow
  , shadow, hardShadow, pcf3x3
  ) where

import Data.ByteString.Builder (Builder, floatLE)
import Data.Word (Word32)
import GameIO.Graphics.Plan (Vec2, Vec3(..), Vec4)
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface
  ( F, Geometry(..), Light(..), Surface(..), atan2E, branch, choose, clamp
  , dot, fresnel, maxE, minE, norm, reflect, reflectedLight, saturate, scale
  , unit, v2, w, x, xy, xyz, y, z )

-- | Shade a base material with a dielectric coating. The last two scalar
-- arguments are coverage and perceptual roughness. Coverage zero recovers
-- 'GameIO.Graphics.Surface.shade'. Emission is added once, outside the coat.
coatedShade :: Geometry l -> Surface l -> F l Float -> F l Float -> [Light l] -> F l Vec3
coatedShade hit base amount rough lights =
  emission base + sum (map (coatedLight hit base amount rough) lights)

-- | One light's contribution, excluding emission. The coat uses a second
-- GGX lobe with normal reflectance 0.04. Its Fresnel term attenuates the
-- base once. There is no refraction or interreflection between layers.
coatedLight :: Geometry l -> Surface l -> F l Float -> F l Float -> Light l -> F l Vec3
coatedLight hit base amount rough light =
  scale (1 - coverage * fresnel 0.04 cosine) (reflectedLight hit base light) +
  scale coverage (reflectedLight hit coat light)
  where
    coverage = saturate amount
    -- Unit metallic weight selects the pure specular lobe with this F0.
    coat = Surface 0.04 rough 1 0
    view = unit (towardEye hit)
    halfCosine towards = dot view (unit (unit towards + view))
    cosine = case light of
      Sun direction _ -> halfCosine direction
      PointLight source _ _ -> halfCosine (source - position hit)
      Ambient _ -> dot view (unit (normal hit))

-- | A spotlight points /away/ from its source. The inner and outer
-- thresholds are cosines of half-angles. Equal values give a hard edge.
data Cone l = Cone
  { coneAxis :: F l Vec3
  , innerCosine :: F l Float
  , outerCosine :: F l Float
  }

-- | A point light with angular falloff. The arguments after the cone match
-- 'PointLight'. Sort and clamp both thresholds to [0,1], then square the
-- fraction between them. A zero axis switches the light off.
spot :: Geometry l -> Cone l -> F l Vec3 -> F l Vec3 -> F l Float -> Light l
spot hit (Cone axis inner outer) source intensity radius =
  shadow (choose (Compare Greater (dot axis axis) 1e-20) (gain * gain) 0)
    (PointLight source intensity radius)
  where
    alignment = dot (unit axis) (unit (position hit - source))
    lo = saturate (minE inner outer)
    hi = saturate (maxE inner outer)
    gain = branch (Compare Greater hi lo) (saturate ((alignment - lo) / (hi - lo)))
      (choose (Compare Less alignment lo) 0 1)

-- | Approximate a luminous line by one direction and one irradiance.
-- Supply the two world-space endpoints, total RGB intensity and minimum
-- attenuation radius. Rebuild at each hit. The direction follows the
-- reflected view ray, so the highlight can extend along the whole line.
-- A collapsed segment behaves like a point light.
strip :: Geometry l -> F l Vec3 -> F l Vec3 -> F l Vec3 -> F l Float -> Light l
strip hit start end intensity radius = Sun toward (scale falloff intensity)
  where
    center = scale 0.5 (start + end) - position hit
    axis = scale 0.5 (end - start)
    extent = norm axis
    u = unit axis
    along = dot center u
    onSegment offset = center + scale (clamp (-extent) extent offset) u
    nearest = onSegment (-along)

    -- Minimize the distance to the mirror ray in its perpendicular plane.
    -- Parallel lines and solutions behind the ray use its origin instead.
    ray = reflect (negate (unit (towardEye hit))) (unit (normal hit))
    across = u - scale (dot u ray) ray
    slope2 = dot across across
    candidate = onSegment (negate (dot center across) / maxE 1e-8 slope2)
    forward = Compare Greater (dot candidate ray) 0
    toward = choose (BoolBinary Both (Compare Greater slope2 1e-8) forward) candidate nearest

    -- Average 1/(h^2 + s^2) over the segment. The atan2 difference
    -- identity avoids subtracting almost equal angles for a distant light.
    -- Lift the line just enough to enforce the requested minimum distance.
    radius2 = maxE 1e-8 (radius * radius)
    perpendicular = center - scale along u
    h2 = maxE 1e-16 (dot perpendicular perpendicular + maxE 0 (radius2 - dot nearest nearest))
    spanArea = 2 * extent * sqrt h2
    angle = atan2E spanArea (h2 + (along - extent) * (along + extent))
    falloff = branch (Compare Greater extent 1e-8) (angle / spanArea)
      (recip (maxE radius2 (dot center center)))

-- | Fold an indexed light source into linear reflected radiance in one
-- bounded shader loop. A count of zero gives black. Add emission separately.
-- For example, @sumLights limit count (pointTable Texture1 32)
-- (reflectedLight hit paint)@. As with 'foldCount', keep derivatives outside
-- the loop when the count can vary between neighboring fragments.
sumLights :: LoopLimit -> F l Word32 -> (F l Word32 -> Light l)
          -> (Light l -> F l Vec3) -> F l Vec3
sumLights limit count fetch response = foldCount Float3 limit count 0 $ \index total ->
  total + response (fetch index)

-- | Read a point source from a nearest-filtered, two-column RGBA32Float
-- texture of the given height. Each row contains @(x,y,z,radius)@ followed
-- by @(red,green,blue,unused)@. Out-of-range rows contribute no light.
pointTable :: TextureSlot -> Word32 -> F l Word32 -> Light l
pointTable _ 0 _ = PointLight 0 0 0
pointTable slot rows index = PointLight (xyz location) intensity (w location)
  where
    row = UnsignedFloat index
    height = FloatLiteral (fromIntegral rows)
    readAt column = SampleAt slot (v2 column ((row + 0.5) / height))
    location = readAt 0.25
    intensity = choose (Compare Less row height) (xyz (readAt 0.75)) 0

-- | Encode one row of a 'pointTable' from position, linear RGB intensity
-- and minimum radius, in the same order as 'PointLight'. Append builders
-- and upload the result as a two-column, nearest-filtered RGBA32Float image.
pointRow :: Vec3 -> Vec3 -> Float -> Builder
pointRow (Vec3 px py pz) (Vec3 r g b) radius =
  foldMap floatLE [px,py,pz,radius,r,g,b,0]

-- | Apply a visibility factor to one source. Shadows leave other sources
-- and material emission alone. Values are clamped to the unit interval.
shadow :: F l Float -> Light l -> Light l
shadow visibility light = case light of
  Sun direction irradiance -> Sun direction (attenuate irradiance)
  PointLight source intensity radius -> PointLight source (attenuate intensity) radius
  Ambient irradiance -> Ambient (attenuate irradiance)
  where
    attenuate = scale (saturate visibility)

-- | One nearest depth comparison. Supply a sampled D32 attachment, a
-- nonnegative bias in window depth units and the receiver's light clip
-- position. Returns one outside the light frustum or on equal depth.
hardShadow :: TextureSlot -> F l Float -> F l Vec4 -> F l Float
hardShadow slot bias clip = projected clip (compareDepth slot bias)

-- | Average nine depth /comparisons/ over a 3 by 3 neighborhood. Pass
-- @(1 / width, 1 / height)@ for the second argument. The depth sampler
-- clamps taps at the edge. The projection and bias match 'hardShadow'.
pcf3x3 :: TextureSlot -> F l Vec2 -> F l Float -> F l Vec4 -> F l Float
pcf3x3 slot texel bias clip = projected clip $ \depth uv ->
  sum [compareDepth slot bias depth (uv + v2 i j * texel) | j <- offsets, i <- offsets] / 9
  where
    offsets = [-1, 0, 1]

compareDepth :: TextureSlot -> F l Float -> F l Float -> F l Vec2 -> F l Float
compareDepth slot bias depth uv =
  choose (Compare LessEqual (depth - maxE 0 bias) (x (SampleAt slot uv))) 1 0

-- Positive-height Vulkan viewport. The projection matrix already flips Y.
-- Guard the divide and the reads together for points behind the projector.
projected :: F l Vec4 -> (F l Float -> F l Vec2 -> F l Float) -> F l Float
projected clip test = branch inside (test (z clip / d) uv) 1
  where
    d = w clip
    uv = scale 0.5 (xy clip / splat d + 1)
    inside = foldr (BoolBinary Both) (Compare Greater d 1e-20)
      [ Compare LessEqual (abs (x clip)) d
      , Compare LessEqual (abs (y clip)) d
      , Compare LessEqual 0 (z clip)
      , Compare LessEqual (z clip) d
      ]
