{-# LANGUAGE DataKinds #-}

module Tidal.Ocean
  ( sky
  , seaVertex
  , seaFragment
  ) where

import GameIO.Graphics.Plan (Vec2, Vec3, Vec4)
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import Tidal.Core (clock, eye, ray, sun)
import Tidal.Optics (cutField)

sky :: FragmentShader
sky = FragmentShader $
  letExpr (Normalize Vector3 ray) $ \direction ->
    letExpr (S.branch (Compare Greater (S.y direction) 0)
      (cloudSky direction) (distantSea direction)) $ \color ->
        S.rgba color 1

cloudSky :: S.F l Vec3 -> S.F l Vec3
cloudSky direction =
  letExpr (S.y direction) $ \elevation ->
  letExpr (sunSeparation direction) $ \sunArc ->
  letExpr (exp (-22 * sunArc)) $ \sunward ->
  letExpr (cloudPlane 940 (S.v2 2.8 0.64) direction) $ \upperWorld ->
  letExpr (S.v2 (0.0015 * S.x upperWorld) (0.0034 * S.y upperWorld + 0.0009 * S.x upperWorld)) $ \cirrus ->
  letExpr (0.66 * S.noise2 cirrus + 0.34 * S.noise2 (S.scale 2.43 cirrus + S.v2 19 6)) $ \filaments ->
  letExpr (cloudPlane 430 (S.v2 1.9 0.42) direction) $ \lowWorld ->
  letExpr (S.v2 (0.0024 * S.x lowWorld + 0.0005 * S.y lowWorld)
                (0.0028 * S.y lowWorld - 0.0006 * S.x lowWorld) + S.v2 4.3 12.1) $ \cloudUV ->
  letExpr (S.noise2 (S.scale 0.74 cloudUV + S.v2 7 51)) $ \shoal ->
  letExpr (cloudUV + S.v2 (0.89 * shoal - 0.45) (0.8 * S.noise2 (cloudUV + S.v2 31 17) - 0.4)) $ \p ->
  letExpr (S.noise2 p) $ \body ->
  letExpr (S.v2 (1.73 * S.x p - 1.39 * S.y p) (1.39 * S.x p + 1.73 * S.y p) + S.v2 14.4 3.6) $ \folds ->
  letExpr (0.501 * body + 0.22 * S.noise2 folds + 0.14 * S.noise2 (S.scale 2.29 folds - S.v2 9 25)
                        + 0.082 * S.noise2 (S.scale 5.8 folds + S.v2 8 11)
                        + 0.057 * S.noise2 (S.scale 13.1 folds - S.v2 51 4)) $ \density ->
  letExpr (S.smoothstep 0.48 0.69 density) $ \opacity ->
    let zenith = S.v3 0.005 0.022 0.088
        blue = S.mix zenith (S.v3 0.023 0.147 0.274) (exp (-5.4 * elevation))
        air = S.mix blue (horizonColor (sunBearing direction)) (exp (-10.5 * elevation)) + solarHalo sunArc
        disc = 1 - S.smoothstep 0.00015 0.00022 sunArc
        sundog = S.scale (exp (-188 * abs (sunArc-0.065)) * (1 - 0.66*opacity)) (S.v3 0.052 0.028 0.014)
        sunlitSky = air + sundog + S.scale disc (S.v3 11 8.2 4.9)
        highCloud = S.mix (S.v3 0.27 0.35 0.52) (S.v3 0.77 0.60 0.46) sunward
        veil = 0.32 * S.smoothstep 0.58 0.83 filaments * S.smoothstep 0.09 0.29 elevation
        behindClouds = S.mix sunlitSky highCloud veil
        litEdge = S.saturate (0.25 + 4.2 * (body - S.noise2 (p + S.v2 0.14 (-0.28))))
        shadow = S.mix (S.v3 0.042 0.056 0.116) (S.v3 0.23 0.114 0.112) sunward
        cream = S.mix (S.v3 0.52 0.54 0.64) (S.v3 1.33 0.88 0.60) sunward
        rim = S.scale ((1 - opacity) * exp (-83 * sunArc)) (S.v3 0.87 0.49 0.26)
        litCloud = S.mix shadow cream (0.19 + 0.76 * litEdge) + rim
        coverage = opacity * S.smoothstep 0.018 0.093 elevation * (1 - 0.49 * exp (-381 * sunArc))
    in S.mix behindClouds litCloud coverage

-- Bow the drifting layer away from the eye. The ray distance then has a
-- finite limit toward the horizon and retains parallax in both views.
cloudPlane :: Float -> S.F l Vec2 -> S.F l Vec3 -> S.F l Vec2
cloudPlane altitude wind direction =
  letExpr (S.maxE 1 (FloatLiteral altitude - S.y eye)) $ \rise ->
  letExpr (S.y direction) $ \elevation ->
    let distance = 2 * rise / (elevation + sqrt (elevation*elevation + 0.00029 * rise))
    in horizontal eye + S.scale distance (horizontal direction) - S.scale clock wind

solarHalo :: S.Scalar l 'FragmentStage -> S.F l Vec3
solarHalo arc = S.scale (0.23 * exp (-26 * arc)) (S.v3 1 0.37 0.14)
             + S.scale (0.75 * exp (-237 * arc)) (S.v3 1 0.65 0.31)

sunSeparation :: S.F l Vec3 -> S.Scalar l 'FragmentStage
sunSeparation direction = 1 - S.clamp (-1) 1 (S.dot direction sun)

horizonColor :: S.Scalar l 'FragmentStage -> S.F l Vec3
horizonColor azimuth =
  S.mix (S.v3 0.13 0.22 0.321) (S.v3 0.69 0.34 0.224)
    (S.smoothstep 0.39 1 azimuth)

sunBearing :: S.F l Vec3 -> S.Scalar l 'FragmentStage
sunBearing direction =
  letExpr (horizontal direction) $ \bearing ->
  letExpr (horizontal sun) $ \lightBearing ->
    S.dot (S.unit bearing) (S.unit lightBearing)

distantSea :: S.F l Vec3 -> S.F l Vec3
distantSea direction =
  letExpr (abs (S.y direction)) $ \elevation ->
  letExpr (sunBearing direction) $ \azimuth ->
  letExpr (sunSeparation direction) $ \sunArc ->
    let haze = exp (-14 * elevation)
        air = horizonColor azimuth + solarHalo sunArc
        color = S.mix (S.v3 0.013 0.065 0.091) air haze
        path = exp (-43 * (1 - S.clamp (-1) 1 azimuth)) * (1 - haze) * exp (-5.3 * elevation)
    in color + S.scale path (S.v3 0.24 0.146 0.071)

-- The same gravity waves displace the mesh and provide the largest normal
-- lobes. The smaller waves appear only in the reflected light.
-- See GPU Gems, "Effective Water Simulation from Physical Models", Chapter 1.
data Wave = Wave
  { headingX :: !Float
  , headingZ :: !Float
  , wavelength :: !Float
  , amplitude :: !Float
  , phaseOffset :: !Float
  }

swell :: [(Wave, (Float, Float))]
swell =
  [ (Wave 0.451 0.893 56.0 0.72 0.8, (292, 410))
  , (Wave (-0.651) 0.759 31.2 0.42 2.1, (169, 358))
  , (Wave 0.941 (-0.338) 17.3 0.24 5.4, (81, 235))
  ]

ripples :: [Wave]
ripples =
  [ Wave 0.387 0.922 8.6   0.138 1.1
  , Wave (-0.226) 0.974 4.7 0.071 4.3
  , Wave 0.786 0.618 2.6   0.041 0.4
  , Wave (-0.804) 0.594 1.42 0.017 2.4
  , Wave 0.605 0.796 0.78  0.008 1.6
  , Wave (-0.957) 0.29 0.41 0.003 5.7
  ]

waveNumber :: Wave -> Float
waveNumber wave = 2 * pi / wavelength wave

heading :: Wave -> Expr l s Vec2
heading wave = S.v2 (FloatLiteral (headingX wave)) (FloatLiteral (headingZ wave))

phase :: Wave -> Expr l s Vec2 -> S.Scalar l s
phase wave position =
  FloatLiteral k * S.dot (heading wave) position - FloatLiteral omega * clock + FloatLiteral (phaseOffset wave)
  where
    k = waveNumber wave
    omega = sqrt (9.81 * k + 0.000074 * k * k * k)

choppiness :: S.Scalar l s
choppiness = 0.67

displacementWeight :: S.Scalar l s -> (Float, Float) -> S.Scalar l s
displacementWeight radius (near, far) = 1 - S.smoothstep (FloatLiteral near) (FloatLiteral far) radius

horizontal :: S.HasZ a => Expr l s a -> Expr l s Vec2
horizontal p = S.v2 (S.x p) (S.z p)

-- Mesh Y is the mean sea level. Its X and Z grid moves with the camera,
-- while the wave phase is evaluated in world coordinates.
seaVertex :: VertexShader
seaVertex = SurfaceVertexShader $
  letVertex (VertexPosition + S.v3 (S.x eye) 0 (S.z eye)) $ \source ->
  letVertex (S.norm (horizontal VertexPosition)) $ \radius ->
  letVertex (source + foldr (moveVertex source radius) 0 swell) $ \surface ->
    VertexOutputs (Transform (Homogeneous surface)) VertexUV VertexColor
      surface VertexNormal source VertexNormal VertexExtra
  where
    moveVertex p radius (wave, distances) rest =
      letExpr (phase wave (horizontal p)) $ \theta ->
      letExpr (FloatLiteral (amplitude wave) * displacementWeight radius distances) $ \height ->
      letExpr (choppiness * cos theta) $ \curl ->
        rest + S.scale height (S.v3 (FloatLiteral (headingX wave) * curl) (sin theta) (FloatLiteral (headingZ wave) * curl))

seaFragment :: FragmentShader
seaFragment = MaskedFragmentShader hidden $
  letExpr (surfaceColor InterpolatedSourcePosition InterpolatedPosition) $ \color ->
    S.rgba color 1
  where
    hidden = BoolBinary Both (Compare Less (S.w (S.uniform 4)) 0) (Compare Less (S.z InterpolatedPosition) 0)

surfaceColor :: S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
surfaceColor source surface =
  letExpr (horizontal source) $ \p ->
  letExpr (S.norm (p - horizontal eye)) $ \radius ->
  letExpr (eye - surface) $ \toEye ->
  letExpr (S.unit toEye) $ \view ->
  letExpr (distantSea (negate view)) $ \farWater ->
    S.branch (Compare Greater radius 363) farWater
      (S.mix (waterRadiance p radius toEye view + surf surface) farWater (S.smoothstep 208 363 radius))

-- When a crest rises through the lower edge of the cut the reflected
-- rims come together. The hot line passes from amber to cold foam.
surf :: S.F l Vec3 -> S.F l Vec3
surf p = S.branch (Compare Less (S.norm (horizontal p)) 26) light 0
  where
    power = S.smoothstep (-0.062) 0.043 (cutField (S.xy p))
    z = abs (S.z p)
    ripple = 0.44 + 0.56*S.noise2 (S.scale 2.1 (horizontal p)+S.v2 0 (-clock))
    wave = 0.5+0.5*sin (8*z - clock*4.4 + 0.47*S.x p + 4.7*ripple)
    line = exp (-3.2*z) + 0.57*exp (-0.43*z)*wave**6
    foam = S.scale (ripple*line) (S.v3 1.51 0.84 0.34)
    mist = S.scale (exp (-0.39*z)) (S.v3 0.025 0.11 0.14)
    light = S.scale power (foam+mist)

waterRadiance :: S.F l Vec2 -> S.Scalar l 'FragmentStage -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
waterRadiance p radius toEye view =
  letExpr ray $ \cameraRay ->
  letExpr (S.norm toEye / S.maxE 0.1 (S.norm cameraRay)) $ \depth ->
  letExpr (projectedPixel cameraRay depth (S.uniform 1)) $ \pixelX ->
  letExpr (projectedPixel cameraRay depth (S.uniform 2)) $ \pixelY ->
  letExpr (foldr (waveNormal p pixelX pixelY radius) 0 swell) $ \longWaves ->
  letExpr (S.scale 0.063 p - S.scale clock (S.v2 0.025 0.056)) $ \windUV ->
  letExpr (S.noise2 windUV) $ \gust ->
  letExpr (p + S.v2 (2.9 * (gust - 0.5)) (3.5 * (S.noise2 (windUV + S.v2 31 6) - 0.5))) $ \ripplesUV ->
  letExpr (foldr (rippleNormal ripplesUV pixelX pixelY) 0 ripples) $ \shortWaves ->
  letExpr (longWaves + shortWaves) $ \field ->
  letExpr (S.v3 (negate (S.x field)) (S.maxE 0.65 (1 - S.w field)) (negate (S.y field))) $ \slope ->
  letExpr (Normalize Vector3 slope) $ \normal ->
  letExpr (S.dot view normal) $ \nDotV ->
  letExpr (reflectedScene view normal nDotV) $ \mirror ->
  letExpr (S.fresnel 0.0204 (abs nDotV) * S.smoothstep (-0.13) 0.085 nDotV) $ \reflectance ->
  letExpr (S.maxE (S.norm pixelX) (S.norm pixelY)) $ \pixelSize ->
  letExpr (surfaceFoam p longWaves radius) $ \foam ->
    let crest = S.smoothstep (-0.7) 0.88 (S.z longWaves)
        backlit = crest * S.saturate (0.42 + S.dot normal sun)
        body = S.mix (S.v3 0.0035 0.022 0.042) (S.v3 0.011 0.127 0.129) (0.27 + 0.60 * backlit)
        reflection = S.mix body mirror (0.87 * reflectance)
        glass = reflection + sunlightOnWater p view slope gust pixelSize
        foamLight = S.mix (S.v3 0.25 0.39 0.43) (S.v3 1.16 0.85 0.57) (S.saturate (S.dot normal sun + 0.21))
    in S.mix glass foamLight foam

-- Project the screen pixel onto the undisplaced sea plane. This avoids
-- fragment derivatives at the discard edge on the far side of the aperture.
projectedPixel :: S.F l Vec3 -> S.Scalar l 'FragmentStage -> S.F l Vec4 -> S.F l Vec2
projectedPixel cameraRay depth basis =
  letExpr (S.y cameraRay) $ \rise ->
    let safeRise = S.choose (Compare Less rise 0) (S.minE (-0.01) rise) (S.maxE 0.01 rise)
        step = horizontal basis - S.scale (S.y basis / safeRise) (horizontal cameraRay)
    in S.scale ((2 * depth) / S.maxE 1 (S.w basis)) step

waveNormal :: S.F l Vec2 -> S.F l Vec2 -> S.F l Vec2 -> S.Scalar l 'FragmentStage
           -> (Wave, (Float, Float)) -> S.F l Vec4 -> S.F l Vec4
waveNormal p pixelX pixelY radius (wave, distances) rest =
  rest + waveField p pixelX pixelY (displacementWeight radius distances) choppiness wave

rippleNormal :: S.F l Vec2 -> S.F l Vec2 -> S.F l Vec2 -> Wave -> S.F l Vec4 -> S.F l Vec4
rippleNormal p pixelX pixelY wave rest = rest + waveField p pixelX pixelY 1 0 wave

-- xy are the tangential height derivatives, z is the height, and w is the
-- first-order compression caused by the horizontal motion of the swell.
waveField :: S.F l Vec2 -> S.F l Vec2 -> S.F l Vec2 -> S.Scalar l 'FragmentStage
          -> S.Scalar l 'FragmentStage -> Wave -> S.F l Vec4
waveField p pixelX pixelY weight chop wave =
  letExpr (phase wave p) $ \theta ->
  letExpr (FloatLiteral (waveNumber wave) * (abs (S.dot dir pixelX) + abs (S.dot dir pixelY))) $ \phaseSpan ->
  letExpr (FloatLiteral (amplitude wave) * weight * (1 - S.smoothstep 0.69 2.68 phaseSpan)) $ \heightScale ->
  letExpr (heightScale * FloatLiteral (waveNumber wave) * cos theta) $ \slope ->
  letExpr (heightScale * sin theta) $ \height ->
    S.v4 (S.x dir * slope) (S.y dir * slope) height (chop * FloatLiteral (waveNumber wave) * height)
  where
    dir = heading wave

reflectedScene :: S.F l Vec3 -> S.F l Vec3 -> S.Scalar l 'FragmentStage -> S.F l Vec3
reflectedScene view normal nDotV =
  letExpr (S.xyz (S.uniform 1)) $ \right ->
  letExpr (S.xyz (S.uniform 2)) $ \up ->
  letExpr (2 * (S.scale nDotV normal - S.v3 0 (S.y view) 0)) $ \bend ->
    let screenUV = S.xy FragmentCoordinates / S.maxE 1 (S.v2 (S.w (S.uniform 1)) (S.w (S.uniform 2)))
        mirrorBasis b = S.v3 (S.x b) (negate (S.y b)) (S.z b)
        offset b = S.dot bend (mirrorBasis b) / S.maxE 0.1 (S.dot b b)
        distortion = S.clamp (-0.094) 0.094 (S.v2 (0.22 * offset right) (-0.13 * offset up))
    in letExpr (screenUV + distortion) $ \uv ->
      let reflected at = SampleAt Texture0 (S.clamp 0.002 0.998 at)
          spread = S.v2 0.0011 (0.0014 + 0.0015 * (1 - abs nDotV))
          filtered = S.scale 0.50 (reflected uv) + S.scale 0.25 (reflected (uv - spread) + reflected (uv + spread))
      in letExpr filtered S.xyz

-- A wide lobe integrates unresolved glints. A tighter lobe follows individual
-- wave facets so the path breaks into moving gold shards.
sunlightOnWater :: S.F l Vec2 -> S.F l Vec3 -> S.F l Vec3 -> S.Scalar l 'FragmentStage
                -> S.Scalar l 'FragmentStage -> S.F l Vec3
sunlightOnWater p view slope gust pixelSize =
  letExpr (S.unit (view + sun)) $ \halfway ->
  letExpr (horizontal slope / S.splat (S.y slope) - horizontal halfway / S.splat (S.maxE 0.12 (S.y halfway))) $ \errorSlope ->
  letExpr (S.smoothstep 0.095 0.47 pixelSize) $ \unresolved ->
  letExpr (S.scale 1.81 p - S.scale clock (S.v2 0.31 0.70)) $ \capillaries ->
  letExpr (errorSlope + S.scale (0.162 * (1 - unresolved))
    (S.v2 (S.noise2 capillaries) (S.noise2 (capillaries + S.v2 4.72 9.15)) - 0.5)) $ \fineSlope ->
  letExpr (0.00165 + 0.0044 * gust + 0.0095 * unresolved) $ \variance ->
    let lightSide = S.smoothstep 0 0.10 (S.y view)
        grazing = lightSide / (0.55 + 3.1 * S.maxE 0 (S.y view))
        miss q = S.dot q (q * S.v2 1.12 0.68)
        fire = S.scale (0.22 * exp (-30 * miss errorSlope)) (S.v3 1 0.48 0.17)
        sparks = S.scale (2.8 * sqrt (0.0032 / variance) * exp (negate (miss fineSlope / variance))) (S.v3 1 0.72 0.40)
    in S.scale grazing (fire + sparks)

surfaceFoam :: S.F l Vec2 -> S.F l Vec4 -> S.Scalar l 'FragmentStage -> S.Scalar l 'FragmentStage
surfaceFoam p longWaves radius =
  letExpr (S.v2 (0.29 * S.x p + 0.20 * S.y p) (0.43 * S.y p - 0.16 * S.x p)
                 - S.scale clock (S.v2 0.15 0.45)) $ \foamUv ->
    let breaking = S.smoothstep 0.075 0.151 (S.w longWaves)
                 * S.smoothstep 0.58 1.09 (S.z longWaves)
        pockets = S.smoothstep 0.47 0.74 (S.noise2 foamUv)
        bubbles = 0.32 + 0.68 * S.smoothstep 0.28 0.67 (S.noise2 (S.scale 3.4 foamUv + S.v2 3 7))
    in 0.84 * breaking * pockets * bubbles * (1 - S.smoothstep 78 179 radius)
