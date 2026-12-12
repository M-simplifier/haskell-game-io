{-# LANGUAGE ImportQualifiedPost #-}

-- | Local atmosphere in linear RGB. Use 'S.through' to apply a segment to
-- a sky or a surface, and compose segments from the eye outward.
module GameIO.Graphics.Atmosphere
  ( fog, heightOpticalDepth, heightFog
  , Spotlight(..), spotScattering
  , phaseRayleigh, AirColumn(..), aerialPerspective
  , MarchSteps, marchSteps, VolumeSample(..), scatteringSample, marchVolume
  , CloudLayer(..), cloudDensity
  ) where

import Data.Word (Word32)
import GameIO.Graphics.Plan (Vec3)
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

-- | Homogeneous fog. Extinction is in inverse world units, the source is
-- the linear RGB radiance approached at great distance, and length is in
-- world units. Negative extinction and length are clamped to zero.
fog :: S.Scalar l s -> Expr l s Vec3 -> S.Scalar l s -> S.Transfer l s
fog extinction source distance =
  fogFromDepth (S.maxE 0 extinction * S.maxE 0 distance) source

-- | Optical depth between two world positions. The extinction takes its
-- base value at and below base Y, then decays exponentially above it.
-- The second scalar is base Y. The first and third scalars are extinction
-- and falloff in inverse world units, both clamped at zero.
heightOpticalDepth :: S.Scalar l s -> S.Scalar l s -> S.Scalar l s
                   -> Expr l s Vec3 -> Expr l s Vec3 -> S.Scalar l s
heightOpticalDepth extinction baseY falloff from to =
  S.maxE 0 extinction * S.norm (to - from) * meanDensity
  where
    lowerY = S.minE (S.y from) (S.y to)
    upperY = S.maxE (S.y from) (S.y to)
    low = lowerY - baseY
    high = upperY - baseY
    verticalSpan = upperY - lowerY
    aboveBase = S.maxE 0 low
    spanAbove = S.choose (Compare Less low 0) (S.maxE 0 high) verticalSpan
    fractionAbove = S.branch (Compare Less low 0)
      (S.branch (Compare Greater high 0) (S.saturate (high / verticalSpan)) 0)
      1
    decay = S.maxE 0 falloff
    meanAbove = exp (negate (decay * aboveBase)) * exponentialMean (decay * spanAbove)
    meanDensity = S.mix 1 meanAbove fractionAbove

-- | Apply analytic height fog to the segment from the eye to the hit. The
-- scalar parameters match 'heightOpticalDepth'; the source color is constant
-- along the segment. Evaluating a local light at one representative point
-- gives a cheap approximation. Use 'marchVolume' for changing illumination.
heightFog :: S.Scalar l s -> S.Scalar l s -> S.Scalar l s -> Expr l s Vec3
          -> Expr l s Vec3 -> Expr l s Vec3 -> S.Transfer l s
heightFog extinction baseY falloff source from to =
  fogFromDepth (heightOpticalDepth extinction baseY falloff from to) source

fogFromDepth :: S.Scalar l s -> Expr l s Vec3 -> S.Transfer l s
fogFromDepth depth source = S.Transfer
  (S.scale (depthLoss depth) source)
  (S.splat (exp (negate depth)))

-- The first four terms of (1 - exp(-x)) / x avoid cancellation at low
-- optical depth. At the switch the omitted term is below 6e-9.
meanSeries :: S.Scalar l s -> S.Scalar l s
meanSeries x = 1 + x * ((-0.5) + x * (1/6 - x/24))

exponentialMean :: S.Scalar l s -> S.Scalar l s
exponentialMean x = S.branch (Compare Less x 0.025)
  (meanSeries x)
  ((1 - exp (negate x)) / x)

depthLoss :: S.Scalar l s -> S.Scalar l s
depthLoss x = S.choose (Compare Less x 0.025)
  (x * meanSeries x)
  (1 - exp (negate x))

-- | A source in world space. The direction points out of the light; a zero
-- axis turns it off. The intensity is linear RGB radiant intensity, so the
-- result divides it by squared distance with a lower bound from the radius.
-- The radius is floored at 1e-4 world units.
-- Cosines mark the full-brightness inner cone and the edge of the outer cone.
-- They are clamped to [-1, 1], with the inner raised to the outer if needed.
-- Equal edges form a hard cone.
data Spotlight l s = Spotlight
  { spotOrigin :: Expr l s Vec3
  , spotDirection :: Expr l s Vec3
  , spotIntensity :: Expr l s Vec3
  , spotMinRadius :: S.Scalar l s
  , spotInnerCosine :: S.Scalar l s
  , spotOuterCosine :: S.Scalar l s
  }

-- | Single-scattering source per unit scattering albedo, at a world
-- position. Pass a unit vector from the eye into the scene, as in
-- 'S.phaseHG'. Positive asymmetry brightens forward scattering when looking
-- toward the light. Multiply by local scattering albedo and light visibility
-- when those vary. The source at the exact lamp center is zero.
spotScattering :: Spotlight l s -> S.Scalar l s -> Expr l s Vec3
               -> Expr l s Vec3 -> Expr l s Vec3
spotScattering spot asymmetry viewRay point =
  S.scale (cone * S.phaseHG asymmetry (negate (S.dot viewRay away)) / attenuation) (spotIntensity spot)
  where
    offset = point - spotOrigin spot
    (away, hasOffset) = directionAndValidity offset
    (axis, hasAxis) = directionAndValidity (spotDirection spot)
    valid = BoolBinary Both hasAxis hasOffset
    cosine = S.clamp (-1) 1 (S.dot axis away)
    outer = S.clamp (-1) 1 (spotOuterCosine spot)
    inner = S.clamp outer 1 (spotInnerCosine spot)
    hasPenumbra = Compare Greater inner outer
    width = S.choose hasPenumbra (inner - outer) 1
    soft = S.smoothstep 0 1 ((cosine - outer) / width)
    hard = S.choose (Compare Less cosine outer) 0 1
    cone = S.choose valid (S.choose hasPenumbra soft hard) 0
    radius = S.maxE 1e-4 (spotMinRadius spot)
    attenuation = S.maxE (radius * radius) (S.dot offset offset)

-- Rescale first so a nonzero direction retains its orientation at any
-- ordinary Float scale, including vectors shorter than Surface.unit's floor.
directionAndValidity :: Expr l s Vec3 -> (Expr l s Vec3, Expr l s Bool)
directionAndValidity direction = (S.unit (direction / S.splat divisor), defined)
  where
    components = abs direction
    largest = S.maxE (S.x components) (S.maxE (S.y components) (S.z components))
    defined = Compare Greater largest 0
    divisor = S.choose defined largest 1

-- | Unpolarized Rayleigh phase function per steradian. The parameter is
-- the cosine between the camera ray and the direction toward the light.
phaseRayleigh :: S.Scalar l s -> S.Scalar l s
phaseRayleigh cosine = (3 / (16*pi)) * (1 + c*c)
  where c = S.clamp (-1) 1 cosine

-- | Integrated optical depths on the eye ray. Rayleigh extinction is
-- entirely scattering and has three wavelength bands. The aerosol term
-- is gray extinction with an independently controlled scattering albedo.
data AirColumn l s = AirColumn
  { rayleighDepth :: Expr l s Vec3
  , aerosolDepth :: S.Scalar l s
  , aerosolAlbedo :: S.Scalar l s
  , aerosolAsymmetry :: S.Scalar l s
  }

-- | RGB transmittance through the column, with a single incident light.
-- Incident linear RGB irradiance and the scattering angle are held fixed
-- along the path. The light's path to the column can be accounted for in
-- that irradiance. Extinction is exact for the supplied depths, while the
-- inscattering uses their equivalent uniform mixture.
aerialPerspective :: AirColumn l s -> Expr l s Vec3 -> S.Scalar l s -> S.Transfer l s
aerialPerspective column irradiance cosine = S.Transfer
  (irradiance * scattered)
  (exp (negate opticalDepth))
  where
    molecular = S.maxE 0 (rayleighDepth column)
    aerosol = S.maxE 0 (aerosolDepth column)
    opticalDepth = molecular + S.splat aerosol
    weightedPhase = S.scale (phaseRayleigh cosine) molecular
      + S.splat (aerosol * (S.saturate (aerosolAlbedo column) * S.phaseHG (aerosolAsymmetry column) cosine))
    scattered = weightedPhase * S.v3 (exponentialMean (S.x opticalDepth))
      (exponentialMean (S.y opticalDepth)) (exponentialMean (S.z opticalDepth))

-- | A fixed midpoint sample count known when compiling the shader.
data MarchSteps = MarchSteps !Word32 !LoopLimit deriving (Eq, Show)

-- | The supported sample counts are 1 through 64.
marchSteps :: Word32 -> Maybe MarchSteps
marchSteps 0 = Nothing
marchSteps count = MarchSteps count <$> loopLimit count

-- | Local coefficients at one point on the ray. Extinction is gray and in
-- inverse world units. The linear RGB source is added radiance per world
-- unit before eye-ray attenuation, including emission and inscattering.
-- Add coefficients to superpose media occupying the same space.
data VolumeSample l s = VolumeSample
  { volumeExtinction :: S.Scalar l s
  , volumeSource :: Expr l s Vec3
  }

instance Semigroup (VolumeSample l s) where
  VolumeSample a j <> VolumeSample b k = VolumeSample (a + b) (j + k)

instance Monoid (VolumeSample l s) where
  mempty = VolumeSample 0 0

-- | A medium with extinction and an asymptotic source, using the same
-- conventions as 'fog'. Multiply incident scattering by albedo in the
-- source color. Zero extinction gives a vacuum.
scatteringSample :: S.Scalar l s -> Expr l s Vec3 -> VolumeSample l s
scatteringSample extinction source = VolumeSample sigma (S.scale sigma source)
  where sigma = S.maxE 0 extinction

-- | Integrate one finite ray segment from front to back. The field receives
-- the unit camera ray and then a world position. It is evaluated at each
-- equal-length subsegment's midpoint. Extinction is clamped at zero after
-- superposition. The caller clips the endpoint to opaque geometry or the
-- end of the participating region. A zero-length segment is transparent.
-- Keep derivatives out of field expressions where control flow may diverge.
marchVolume :: MarchSteps
            -> (Expr l s Vec3 -> Expr l s Vec3 -> VolumeSample l s)
            -> Expr l s Vec3 -> Expr l s Vec3 -> S.Transfer l s
marchVolume (MarchSteps count limit) field from to =
  S.Transfer (S.xyz packed) (S.splat (S.w packed))
  where
    delta = to - from
    distance = S.norm delta
    samples = FloatLiteral (fromIntegral count)
    lengthPerStep = distance / samples
    ray = S.scale (recip distance) delta
    empty = S.v4 0 0 0 1
    packed = S.branch (Compare Greater distance 0)
      (foldCount Float4 limit (UnsignedLiteral count) empty advance)
      empty
    advance index accumulated =
      let point = from + S.scale ((UnsignedFloat index + 0.5) / samples) delta
          VolumeSample sigma source = field ray point
          depth = S.maxE 0 sigma * lengthPerStep
          weight = S.w accumulated * lengthPerStep * exponentialMean depth
          radiance = S.xyz accumulated + S.scale weight source
          transmittance = S.w accumulated * exp (negate depth)
      in S.rgba radiance transmittance

-- | A procedural cloud layer along world Y. Scale sets the size of major
-- features in world units. Coverage and erosion are in [0, 1]. The offset
-- advects the noise in world units, leaving the base and top at fixed Y.
data CloudLayer l s = CloudLayer
  { cloudBaseY :: S.Scalar l s
  , cloudTopY :: S.Scalar l s
  , cloudScale :: S.Scalar l s
  , cloudCoverage :: S.Scalar l s
  , cloudErosion :: S.Scalar l s
  , cloudOffset :: Expr l s Vec3
  }

-- | Unitless billowing density with a low, flat base and tapered crown.
-- Density vanishes outside the layer, at zero coverage, and for a layer
-- without positive thickness. Scale is floored at 1e-4 world units.
-- Keep transformed lattice coordinates within the signed 32-bit range.
cloudDensity :: CloudLayer l s -> Expr l s Vec3 -> S.Scalar l s
cloudDensity layer point = S.branch inside (profile * shape) 0
  where
    base = cloudBaseY layer
    top = cloudTopY layer
    cover = S.saturate (cloudCoverage layer)
    inside = BoolBinary Both (Compare Greater cover 0)
      (BoolBinary Both (Compare Greater (S.y point) base) (Compare Less (S.y point) top))
    height = (S.y point - base) / (top - base)
    profile = S.smoothstep 0 0.16 height * (1 - S.smoothstep 0.55 1 height)
    localPoint = point - S.v3 0 base 0 - cloudOffset layer
    q = S.scale (recip (S.maxE 1e-4 (cloudScale layer))) localPoint
    billows = 0.7 * noise3 q + 0.3 * noise3 (S.scale 2.03 q + S.v3 8.57 11.93 5.28)
    core = S.saturate (2 * (billows - (1 - cover)) / S.maxE 1e-6 cover)
    detail = noise3 (S.scale 4.11 q + S.v3 14.39 2.68 19.01)
    shape = S.saturate (core - S.saturate (cloudErosion layer) * detail * (1 - core))

-- Cubic value noise matching Surface.noise2's integer hash convention.
noise3 :: Expr l s Vec3 -> S.Scalar l s
noise3 point = S.mix (slice 0) (slice 1) (S.z smooth)
  where
    cell = S.floorE point
    smooth = S.smoothstep 0 1 (S.fract point)
    slice k = S.mix (row 0 k) (row 1 k) (S.y smooth)
    row j k = S.mix (corner 0 j k) (corner 1 j k) (S.x smooth)
    corner i j k =
      let mul n u = UnsignedBinary MultiplyU u (UnsignedLiteral n)
          xor = UnsignedBinary Xor
          shift n u = UnsignedBinary RightShift u (UnsignedLiteral n)
          scramble n u = xor u (shift n u)
          key n coordinate offset = mul n (SignedBits (coordinate + offset))
          hash = xor (key 0x9e3779b1 (S.x cell) i) (key 0x85ebca77 (S.y cell) j)
          salted = xor (xor hash (key 0xc2b2ae3d (S.z cell) k)) (UnsignedLiteral 0x632be5ab)
          bits = scramble 16 (mul 0x846ca68b (scramble 15 (mul 0x7feb352d (scramble 16 salted))))
      in UnsignedFloat (shift 8 bits) / 16777216
