module Tidal.Whale (Pod, raise, rocks, sail) where

import Control.Monad.Trans.Cont (ContT)
import Flight
import GameIO.Graphics
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import Tidal.Core

data Pod = Pod Mesh Material Mesh Material Mesh Material

raise :: Renderer -> ContT a IO Pod
raise r = Pod
  <$> upload r shell <*> paint r WorldAlpha swim stainedGlass
  <*> upload r tracery <*> paint r WorldAlpha swim lamp
  <*> upload r stacks <*> paint r WorldDepth defaultVertexShader headland

sail :: Pod -> View -> Shot -> [WorldDraw]
sail (Pod hide skin spines light _ _) v shot = concatMap glide procession
  where
    t = shotSeconds shot
    glide (centre, size, yaw, phase) =
      let model = translateMat4 centre `multiplyMat4` rotateYMat4 yaw
                `multiplyMat4` scaleMat4 (Vec3 size size size)
          params = inputs v [] (mat4Columns model ++ [Vec4 phase size 0 0])
          part mesh material = WorldDrawWith mesh material params (matrix v)
      in [part hide skin, part spines light]
    procession =
      [ (Vec3 (55-3.8*t) 12 (39+1.1*t), 0.23, -1.12, 2.8)
      , (Vec3 (74-3.3*t) 18 (47+0.55*t), 0.15, -1.27, 1.7)
      , (Vec3 (-25+1.55*t) (6.7+1.4*sin (t*0.62)) (56+2.25*t), 1, 0.44, 0)
      ]

rocks :: Pod -> View -> WorldDraw
rocks (Pod _ _ _ _ coast stone) view = draw view coast stone

-- One continuous mantle, from the raised sternum into the thin tips.
-- Positive Z is the animal's leading edge. The opposite side of the
-- trailing ridge is parameterised backwards so the two surfaces meet.
profile :: Float -> Float -> Vec3
profile spanwise angle =
  let q = abs spanwise
      root = exp (-24*q*q)
      chord = 10.4*(1-q**1.8)**0.67 + 10*root
      crown = 1.3 + 4.5*root - 11*q**1.55
      x = 43*spanwise
      y = (4.7*root + 1.42*(1-q)) * sin angle
        + 1.2*(1-q)*(0.56+cos angle) + 3.1*q*q
      z = crown + chord*cos angle - 18*root*((1-cos angle)/2)**4
  in Vec3 x y z

shell :: [Patch]
shell = [grid 168 50 $ \u v ->
    let x = 2*u-1
        a = turn*v
        p = profile x a
        side = profile (min 1 (x+0.001)) a `minus` profile (max (-1) (x-0.001)) a
        sweep = profile x (a+0.003) `minus` profile x (a-0.003)
    in vertex p (unit (side `cross` sweep)) white u v]

tracery :: [Patch]
tracery =
  [ tube 110 6 (Vec3 0 1 0) (\u -> profile (u*2-1) 0) (\u -> 0.075+0.11*sin (pi*u)) amber
  , tube 72 5 (Vec3 0 1 0) (\u -> profile (u*2-1) pi) (const 0.062) ice
  , tube 72 8 (Vec3 0 1 0) (\u -> Vec3 (2.1*u*sin (u*7)) (6*u) (-25-37*u))
      (\u -> 0.82*(1-u)**1.8+0.028) indigo
  ] ++ concatMap details [-1,1]
  where
    amber = Color 1.96 0.94 0.23 0.85
    indigo = Color 0.008 0.027 0.075 0.77
    ice = Color 0.44 1.61 2.30 0.8
    cheek s u = Vec3 (s*(4.9+5.5*u)) (0.59+2.52*u-0.81*sin (pi*u))
        (23.44-8.96*u)
    details s =
      [ tube 24 10 (Vec3 0 1 0) (cheek s) (\u -> 0.9*sin (pi*u)) indigo
      , tube 24 7 (Vec3 0 1 0) (\u -> cheek s u `plus` Vec3 (s*0.59) 0.42 0.61)
          (\u -> 0.12*sin (pi*u)) amber
      , oval 18 10 (Vec3 (s*7.92) 1.11 19.92) (Vec3 0.39 0.26 0.48) ice
      , tube 44 8 (Vec3 0 1 0) (\u -> Vec3 (s*(5.8+4.7*sin (2.5*u)))
            (0.71-3.8*sin (3.35*u)+0.44*u*u) (18.8+11*u))
          (\u -> 0.83*(1-u)**1.4+0.031) indigo
      , tube 56 5 (Vec3 0 1 0) (\u -> Vec3 (s*(5.8+4.7*sin (2.5*u)+0.19))
            (1.32-3.8*sin (3.35*u)) (18.8+11*u))
          (\u -> 0.093*(1-u)+0.027) amber
      , tube 44 6 (Vec3 0 1 0) (\u -> Vec3 (s*(2.7+5.2*u))
           (5.28+10.1*u+1.37*sin (4*u)) (13-17*u*u))
          (\u -> 0.54*(1-u)+0.009) indigo
      , tube 32 5 (Vec3 0 1 0) (\u -> Vec3 (s*(2.7+5.2*u))
           (5.28+10.1*u+1.37*sin (4*u)) (13.39-17*u*u))
          (\u -> 0.108*(1-u)+0.027) amber
      ] ++
      -- Baleen etched into the underbelly.
      [ tube 24 5 (Vec3 0 1 0) (\u -> profile (s*(0.027+i*0.017+0.19*u))
            (turn - 0.64 - u*(1.74-0.068*i))) (\u -> 0.04+0.081*sin (pi*u)) ice
      | i <- [0..7] ] ++
      [ tube 24 4 (Vec3 1 0 0) (\u ->
          let q = 0.1+0.068*i
          in profile (s*q) pi `plus` Vec3 (s*u*(9+3*sin i))
             (u*(2.1+sin (4*u+i))) (-u*(27-12*q+6*sin (i*1.73))))
          (\u -> 0.26*(1-u)**2+0.02) (if odd k then ice else indigo)
      | k <- [0..12::Int], let i = fromIntegral k ] ++
      -- A pair of long sensory filaments, curling from below the eyes.
      [ tube 64 5 (Vec3 0 1 0) (\u -> Vec3 (s*(6.15+12.5*u+3*sin (4*u)))
          (-0.35-u*(6.8+1.26*cos (9*u+i))) (19+11*sin (3.6*u)-21*u*u))
          (\u -> 0.17*(1-u)+0.036) (if i == 0 then ice else amber)
      | i <- [0,1.9] ]

-- Curvature propagates out along the span. The trailing edge lags the
-- leading edge. The long vanes behind the mantle carry a slower wave.
swim :: VertexShader
swim = SurfaceVertexShader $
  letVertex (MakeMat4 (S.uniform 5) (S.uniform 6) (S.uniform 7) (S.uniform 8)) $ \model ->
  let x = S.x VertexPosition
      y = S.y VertexPosition
      z = S.z VertexPosition
      q = abs x/43
      tailBend = S.smoothstep 1 48 (-z)
      phase = 3.42 + clock*1.02 - 2.24*q + z*0.054 + S.x (S.uniform 9)
      amplitude = 16.6*q*q + 1.63*q
      lateral = x*(1-0.121*q*sin phase*sin phase) + 4.6*tailBend*sin phase
      lift = amplitude*sin phase + tailBend*6.7*cos (phase+0.72) + 0.75*sin (clock+0.13*z)
      local = S.v3 lateral (y+lift) z
      slope = signum x * (0.73*q*sin phase-0.86*q*q*cos phase)
      normal = VertexNormal - S.scale (S.y VertexNormal)
        (S.v3 slope 0 (0.054*amplitude*cos phase))
  in letVertex (MatrixVector model (Homogeneous local)) $ \world ->
     VertexOutputs (Transform world) VertexUV VertexColor (S.xyz world)
       (S.xyz (MatrixVector model (S.rgba normal 0))) VertexPosition VertexNormal VertexExtra

stainedGlass :: FragmentShader
stainedGlass = FragmentShader $
  letExpr (S.unit InterpolatedNormal) $ \n ->
  letExpr (S.unit (eye-InterpolatedPosition)) $ \e ->
  letExpr InterpolatedSourcePosition $ \local ->
  let stripe = abs (S.x local)
      arch = S.z local + 0.012*stripe*stripe
      fresnel = (1-S.saturate (abs (S.dot n e))) ** 2.1
      veins = 0.45*stripe + 0.031*arch*arch + 0.74*sin (0.81*arch+0.13*stripe)
      copper = 0.5+0.5*cos (2.2*veins-1.7*clock)
      ribs = (0.5+0.5*cos (3.6*stripe + 0.57*arch+1.21*sin (0.34*arch))) ** 16
      current = 0.5+0.5*sin (0.77*arch+1.4*sin (0.3*stripe)-1.61*clock)
      dorsal = S.smoothstep (-0.7) 0.85 (S.y n)
      body = S.mix (S.v3 0.003 0.032 0.096) (S.v3 0.002 0.008 0.032) dorsal
      opal = S.mix (S.v3 0.009 0.073 0.16) (S.v3 0.034 0.47 0.59) (current*0.91)
      scatter = S.scale (0.044+0.22*current+0.29*fresnel) opal
      patternUV = S.v2 (stripe + 0.52*sin (0.71*arch)) (arch + 0.2*S.y local)
      cells = S.scale 0.71 patternUV
      randomValue = S.noise2 (S.floorE cells + S.v2 316 19)
      fleck = S.norm (S.fract cells - S.v2 (0.18+0.64*randomValue) (0.82-0.64*randomValue))
      stars = S.smoothstep 0.41 0.95 randomValue * exp (-64*fleck*fleck)
      azure = S.v3 0.34 1.87 2.22
      veinLight = S.scale (0.062*ribs + 1.25*stars + 0.17*fresnel) azure
      caustic = sin (1.75*stripe+1.57*sin (1.31*arch)) + sin (1.78*arch+2.6*sin (0.79*stripe))
      net = exp (-21*abs (caustic+0.31*cos (clock-0.76*arch)))
      iridescence = S.scale (0.11*copper*fresnel + 0.29*net*current) (S.v3 1.65 0.73 0.29)
      opacity = 0.58+0.25*fresnel+0.07*current
      glint = (S.saturate (S.dot e (S.reflect (-sun) n))) ** 24
      shine = S.scale (glint*0.75) (S.v3 1.93 1.14 0.49)
  in S.rgba (body+scatter+veinLight+iridescence+shine) opacity

lamp :: FragmentShader
lamp = FragmentShader $
  let p = S.x InterpolatedUV
      color = S.xyz InterpolatedColor
      n = S.unit InterpolatedNormal
      shimmer = 0.65 + 0.26*cos (17*p-3*clock) + 0.21*S.dot n sun
      fresnel = S.fresnel 0.03 (abs (S.dot (S.unit (eye-InterpolatedPosition)) n))
  in S.rgba (S.scale shimmer color + S.scale fresnel (S.v3 0.08 0.29 0.53)) (S.w InterpolatedColor)

-- Each skerry grows from a fractured column. Satellite columns share its
-- inclination and layers but have independent heights, widths and fluting.
stacks :: [Patch]
stacks = concat
  [ [ column i j (x+offsetX) (z+offsetZ) (radius*scale) (height*lift) lean
    | j <- [0..9]
    , let k = i*97+j
          a = turn*salt (k+737)
          q = if j == 0 then 0 else 0.5+1.48*salt (k+57)
          offsetX = radius*q*cos a
          offsetZ = radius*q*sin a
          scale = if j == 0 then 1 else 0.15+0.44*salt (k+821)
          lift = 1-0.43*q + 0.23*(salt (k+342)-0.5)
    ]
  | (i,(x,z,radius,height,lean)) <- zip [0..] (nearby ++ distant)
  ]
  where
    nearby =
      [ (-35,104,4,20,0.33),(-39,100,5,31,0.24),(-25,92,1.9,11,0.31)
      , (28,75,4,23,-0.26),(36,69,4,32,-0.23),(31,78,5,12,-0.12)
      , (-48,24,5,38,0.22),(-37,14,4,24,0.31),(54,15,6,20,-0.26)
      ]
    distant =
      [ (x,z,radius,height,lean)
      | i <- [0..51::Int]
      , let s = if even i then 1 else -1
            z = 24+salt (i+674)*183
            x = s*(43+salt (i+414)**1.32*138+12*sin (0.072*z)**2)
            radius = 2+8*salt (i+33)
            height = (7+(3+0.48*abs x)*salt (i+148)**3)
                   * (if x > 0 && z < 58 then 0.7 else 1)
            lean = -s*(0.05+0.34*salt (i+416))
      ]
    column i j x z radius height lean = grid 10 7 $ \u v ->
      let a = turn*u
          k = fromIntegral (i*191+j) * 0.731
          facets = 0.85 + 0.17*sin (k+3*a) + 0.16*sin (7*k+5*a+0.79*v)
          shoulder = 1-0.32*v-0.3*smooth 0.04 0.51 v + 0.08*sin (9*v+0.73*k)
          width = radius*facets*shoulder*(1-smooth 0.85 1 v)
          y = -12 + height*v*(1+0.052*sin (a+v+k))
          body = Vec3 (x+width*cos a+v*v*lean*height) y (z+width*sin a+v*height*0.13)
          n = unit (Vec3 (cos a) (0.06-lean*cos a) (sin a))
      in vertex body n (Color 0.021 0.078 0.127 1) u v

headland :: FragmentShader
headland = FragmentShader $
  let p = InterpolatedPosition
      facet = S.unit (Cross (Derivative ScreenY Float3 p) (Derivative ScreenX Float3 p))
      n = S.unit (S.mix InterpolatedNormal (S.scale (signum (S.dot facet InterpolatedNormal)) facet) 0.85)
      h = S.y p
      d = S.norm (eye-p)
      ridges = S.noise2 (S.v2 (S.x p*0.42 + S.z p*1.1) (h*0.15))
      strata = 0.5+0.5*sin (4.1*h+1.5*ridges+0.52*S.x p)
      daylight = S.saturate (S.dot sun n + ridges*0.43-0.16)
      warm = S.v3 0.44 0.25 0.16
      stone = S.scale (0.11 + 0.21*ridges + 0.15*strata) (S.xyz InterpolatedColor)
            + S.scale (daylight*daylight*(0.52 + 0.3*strata)) warm
      waterline = S.scale (exp (-2.47*abs (h+9.74+0.3*ridges))) (S.v3 0.12 0.38 0.37)
      haze = S.v3 0.153 0.247 0.33 + S.scale (0.29 * S.saturate (S.dot sun (S.unit (p-eye)))**6)
        (S.v3 1.5 0.51 0.07)
      fog = exp (-0.000061*d*d) * (1-0.16*exp (-0.32*abs (h+10)))
  in S.rgba (S.mix haze (stone+waterline) fog) 1
