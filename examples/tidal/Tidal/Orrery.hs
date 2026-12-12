module Tidal.Orrery (Clock, wind, revolve, passage) where

import Control.Monad.Trans.Cont (ContT)
import Flight
import GameIO.Graphics
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import Tidal.Core
import Tidal.Optics (hiddenByCut)

data Clock = Clock Material Mesh Material InstanceTemplate Instances Material Material

wind :: Renderer -> ContT a IO Clock
wind r = Clock
  <$> paint r OverlayReplace defaultVertexShader eclipse
  <*> upload r mechanism
  <*> paint r WorldDepth brass gold
  <*> retire (createInstanceTemplate r corners) (destroyInstanceTemplate r)
  <*> retire (createInstances r sparks) (destroyInstances r)
  <*> paint r WorldAdditive orbit spark
  <*> paint r WorldAdditive dart scales
  where
    corners = [Vec3 x y 0 | (x,y) <- [(-1,-1),(1,-1),(-1,1),(-1,1),(1,-1),(1,1)]]

revolve :: Clock -> View -> Shot -> Frame
revolve (Clock night dial metal pointMesh lights fire _) view shot =
  FrameWithBackground (Color 0 0 0 1)
    [OverlayBatchWith Nothing night (inputs view [] []) (screen (film view))]
    (wheels ++ [swarm]) []
  where
    t = shotSeconds shot
    wheel x y depth size tilt pitch yaw rate =
      let spin = rollPitchYaw (rate*t) 0 0
          slant = rollPitchYaw tilt pitch yaw `multiplyMat4` spin
          model = translateMat4 (Vec3 x y (-depth)) `multiplyMat4` slant
                `multiplyMat4` scaleMat4 (Vec3 size size size)
      in WorldDrawWith dial metal (inputs view [] (mat4Columns model)) (matrix view)
    wheels =
      [ wheel 0 1 31 22 0.25 (-0.58) (-0.36) 0.31
      , wheel 4 (-2) 65 40 0.42 0.94 0.32 (-0.17)
      , wheel (-4) 7 99 59 (-0.43) 0.16 1.03 0.124
      , wheel 1 12 144 66 0.2 0.29 (-0.56) (-0.092)
      , wheel 11 18 207 109 (-0.4) 1.12 (-0.12) 0.061
      ]
    swarm = WorldInstances pointMesh lights fire (inputs view [] []) (matrix view)

-- The corona revolves in the opposite direction to the innermost gear.
-- Build the eclipse from a direction, so that turning the camera around
-- reveals a different, dark half of the sky.
eclipse :: FragmentShader
eclipse = FragmentShader $
  letExpr (S.unit ray) $ \d ->
  let axis = S.unit (S.v3 (-0.11) 0.143 (-1))
      dist = S.norm (d-axis)
      p = S.xy d - S.xy axis
      angle = S.atan2E (S.y p) (S.x p+1e-7)
      band = S.y d + 0.305*S.x d - 0.08
      ring = dist - 0.192
      jet = 0.7+0.15*sin (13*angle+clock) + 0.09*sin (39*angle-1.5*clock)
            + 0.08*sin (66*angle-0.65*clock)
      uvw = S.xy d + S.scale (S.z d) (S.v2 (-0.51) 0.47)
      cloud = 0.57*S.noise2 (S.scale 4.7 uvw + S.v2 (clock*0.014) 0)
            + 0.29*S.noise2 (S.scale 13.6 uvw - S.v2 1.05 (clock*0.013))
            + 0.14*S.noise2 (S.scale 43 uvw)
      dust = exp (-5.2*abs (band + 0.28*(cloud-0.5)))
      wine = S.mix (S.v3 0.0009 0.001 0.004) (S.v3 0.056 0.005 0.027)
             (S.saturate (1.15*cloud + 0.26*dust - 0.26))
      atmosphere = wine + S.scale (dust*dust*cloud) (S.v3 0.27 0.021 0.006)
      flare = exp (-11*abs ring)*jet + 0.19*exp (-3*dist)
      corona = S.scale flare (S.v3 1.8 0.13 0.037)
              + S.scale (exp (-113*abs ring)) (S.v3 7.8 2.05 0.21)
              + S.scale (exp (-348*abs ring)) (S.v3 8.4 8.1 5.4)
      shadow = S.v3 0.003 0.001 0.005 + S.scale (exp (-150*abs ring)) (S.v3 0.9 0.075 0.009)
      result = S.mix shadow (atmosphere+corona) (S.smoothstep (-0.002) 0.002 ring)
  in S.rgba result 1

-- A wheel is a family of annular sectors and their bevels. Each sector
-- has its own thickness and sweep; the punched gaps are open at any angle.
mechanism :: [Patch]
mechanism =
  concat
    [ ring 192 0 1 0.977 1.019 0.034 tarnish
    , ring 192 0 1 0.965 0.974 0.021 hot
    , ring 192 0 1 1.018 1.033 0.017 goldLeaf
    , ring 192 0 1 1.162 1.169 0.018 goldLeaf
    , ring 192 0 1 0.87 0.874 0.017 hot
    , ring 192 0 1 1.217 1.22 0.009 hot
    ] ++ concat
    [ ring 5 a 0.034 1.043 1.109 0.032 tarnish
      ++ ring 5 (a+0.004) 0.023 1.103 1.115 0.037 goldLeaf
      ++ ring 2 a 0.0075 0.934 (if major then 1.305 else 1.186) 0.055 goldLeaf
      ++ ring 2 (a+0.009) 0.004 1.135 1.235 0.036 hot
    | i <- [0..23::Int], let a = fromIntegral i/24; major = i `mod` 3 == 0 ]
    ++ concat
    [ ring 1 a 0.0019 (if i `mod` 4 == 0 then 0.883 else 0.918) 0.956 0.007
        (if i `mod` 6 == 0 then hot else goldLeaf)
    | i <- [0..119::Int], let a = fromIntegral i/120 ]
  where
    tarnish = Color 0.023 0.012 0.019 0
    goldLeaf = Color 0.35 0.124 0.029 0.01
    hot = Color 1.12 0.36 0.061 0.61
    ring n start spanAngle inner outer width color =
      [ grid n 1 $ \u v ->
        let a = turn*(start + u*spanAngle)
            (r,z,s,t) = case face of
              0 -> (lerp inner outer v, width, 0,1)
              1 -> (lerp inner outer v, -width, 0,-1)
              2 -> (inner, (2*v-1)*width, -1,0)
              _ -> (outer, (2*v-1)*width, 1,0)
        in vertex (Vec3 (r*cos a) (r*sin a) z) (Vec3 (s*cos a) (s*sin a) t)
          color (start+u*spanAngle) v
      | face <- [0..3::Int] ]

brass :: VertexShader
brass = SurfaceVertexShader $
  letVertex (MakeMat4 (S.uniform 5) (S.uniform 6) (S.uniform 7) (S.uniform 8)) $ \model ->
  letVertex (MatrixVector model (Homogeneous VertexPosition)) $ \world ->
  VertexOutputs (Transform world) VertexUV VertexColor (S.xyz world)
    (S.xyz (MatrixVector model (S.rgba VertexNormal 0))) VertexPosition VertexNormal VertexExtra

gold :: FragmentShader
gold = FragmentShader $
  let n = S.unit InterpolatedNormal
      p = InterpolatedPosition
      e = S.unit (eye-p)
      light = S.unit (S.v3 (-0.18) 0.24 (-1))
      v = S.y InterpolatedUV
      edge = 1-S.smoothstep 0.017 0.099 (S.minE v (1-v))
      enamel = S.xyz InterpolatedColor
      sweep = S.saturate (0.52+0.49*sin (15*S.x InterpolatedUV + 0.65*clock))
      amount = S.w InterpolatedColor
      halo = S.saturate (S.dot (S.reflect (-light) n) e) ** 12
      lamp = S.saturate (S.dot n light + 0.09)
      rim = (1-S.saturate (abs (S.dot n e)))**4
      depth = S.norm (p-eye)
      goldLine = S.v3 1.65 0.62 0.108
      reflected = S.scale (0.04+lamp*0.22+amount*(0.24+0.92*sweep)) enamel
      sparkles = S.scale (0.083*rim+0.56*edge*sweep+halo) goldLine
      -- Close up, a train of small eclipses is engraved in each shadow.
      arc = S.x InterpolatedUV * 118
      q = S.v2 (S.fract arc-0.5) (v-0.5)
      face = 1 - S.smoothstep 0.007 0.026 (abs (S.norm q - 0.197))
      crescent = S.smoothstep 0.1 0.22 (S.norm (q + S.v2 (0.23*sin (S.floorE arc)) 0))
      scaleMark = (1-S.smoothstep 0 0.035 (abs (S.y q))) * S.smoothstep 0.25 0.45 (abs (S.x q))
      reveal = (1-S.smoothstep 9 34 depth) * (face*crescent+scaleMark)
      engraving = S.scale (reveal*(0.31+0.44*sweep)) goldLine
      smoke = S.v3 0.044 0.004 0.011
  in S.rgba (S.mix smoke (reflected+sparkles+engraving) (exp (-0.0076*depth))) 1

sparks :: [InstanceData]
sparks =
  [ InstanceData (Vec4 radius phase z size)
      (Vec4 rate vertical pitch wander) (255,hue,42,255) (fromIntegral i)
  | i <- [1..7600]
  , let radius = 2.5 + 83.5*salt (i+4)**1.4
        phase = turn*salt (i+157)
        z = -2.2 - 184*salt (i+87)
        size = 0.027 + 0.23*salt (i+39)**4
        rate = (if even i then 1 else -1)*(0.1+0.55*salt (i+129))
        vertical = (salt (i+418)-0.5)*18
        pitch = if i `mod` 3 == 0 then 0.82 else 0.28
        wander = turn*salt (i+565)
        hue = round (42+156*salt (i+259))
  ]

orbit :: VertexShader
orbit = SurfaceVertexShader $
  let r = S.x InstanceRoot
      angle = S.y InstanceRoot + clock*S.x InstanceParameters
      x = r*cos angle
      z = S.z InstanceRoot
      phase = S.w InstanceParameters
      y = S.y InstanceParameters + r*sin angle*S.z InstanceParameters - 0.29*x + 2.6*sin (clock+phase)
      center = S.v3 x y z
      flicker = 0.7+0.3*sin (3*clock + phase + 0.1*x)
      size = S.w InstanceRoot*flicker+0.00157*S.norm (eye-center)
      offset = S.scale (S.x VertexPosition*size*1.54) (S.unit (S.xyz (S.uniform 1)))
             + S.scale (S.y VertexPosition*size) (S.unit (S.xyz (S.uniform 2)))
      p = center+offset
  in VertexOutputs (Transform (Homogeneous p)) (S.xy VertexPosition) InstanceColor p
       VertexNormal VertexPosition VertexNormal VertexExtra

spark :: FragmentShader
spark = FragmentShader $
  let r = S.dot InterpolatedUV InterpolatedUV
      energy = 3.6*exp (-32*r)+0.24*exp (-5*r)
  in S.rgba (S.scale energy (S.xyz InterpolatedColor)) 1

-- Two spirals of scales peel away from the clock and skim the swell.
-- The centre and the tangent of a dart follow the same helix. The CPU
-- streams these waypoints, the GPU gives each one a tapered luminous wake.
passage :: Clock -> View -> Shot -> WorldDraw
passage (Clock _ _ _ corners _ _ glow) view shot =
  WorldGenerate corners 372 (waypoint (shotSeconds shot)) glow (inputs view [] []) (matrix view)

waypoint :: Float -> Int -> InstanceData
waypoint t i = InstanceData (Vec4 x y z size) (Vec4 dx dy 1 intensity) color (fromIntegral i)
  where
    z = -168 + salt (i+219)*264 + 11.6*t
    phase = 0.62*t + z*0.119 + 0.55*sin (z*0.17) + 1.21*salt (i+34)
          + if even i then 0 else pi
    bearing = 0.119 + 0.0935*cos (z*0.17)
    spread = 2.9 + 4.2*salt (i+93)**2
    pool = smooth 1 47 z
    x = spread*cos phase + (13*pool)*sin (0.057*z)
    y = 0.72*spread*sin phase - 3.1*pool
    dx = -spread*bearing*sin phase + 0.741*pool*cos (0.057*z)
    dy = 0.72*spread*bearing*cos phase
    size = 0.049 + 0.145*salt (i+47)**2
    intensity = (0.6+0.4*sin (phase*3)) * (1-smooth 86 133 z) * smooth (-76) (-20) z
    color = if i `mod` 4 == 0 then (92,216,255,255) else (255,166,57,255)
{-# INLINE waypoint #-}

dart :: VertexShader
dart = SurfaceVertexShader $
  let centre = S.xyz InstanceRoot
      radius = S.w InstanceRoot
      axis = S.unit (S.xyz InstanceParameters)
      normal = S.unit (Cross axis (eye-centre))
      tailLength = S.x VertexPosition
      width = S.y VertexPosition
      p = centre + S.scale (radius*width) normal + S.scale (radius*3.9*tailLength) axis
  in VertexOutputs (Transform (Homogeneous p)) (S.xy VertexPosition)
       (S.rgba (S.xyz InstanceColor) (S.w InstanceParameters))
       p normal VertexPosition VertexNormal VertexExtra

scales :: FragmentShader
scales = MaskedFragmentShader hiddenByCut $
  let p = InterpolatedUV
      radius = S.dot p p
      fade = S.saturate ((S.x p + 1)*0.55)
      pointLight = S.v2 (3*(S.x p-0.51)) (S.y p)
      power = (3.9*exp (-8*S.dot pointLight pointLight) + 0.61*exp (-4*radius))*fade
      visible = S.smoothstep 0.9 3 (S.norm (eye-InterpolatedPosition))
  in S.rgba (S.scale power (S.xyz InterpolatedColor)) (visible*S.w InterpolatedColor)
