module Tidal.Optics (Optics, grind, glass, compose, glare, expose, hiddenByCut, cutField) where

import Control.Monad.Trans.Cont (ContT)
import GameIO.Graphics
import GameIO.Graphics.Aperture
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import Tidal.Core

data Optics = Optics Mesh Material Mesh Material Material Material Material

grind :: Renderer -> ContT a IO Optics
grind r = Optics
  <$> upload r [grid 1 1 $ \u v -> Vertex (2*u-1) (2*v-1) 0 u v white]
  <*> paint r WorldDepthLessOrEqual defaultVertexShader opening
  <*> upload r [grid 240 1 $ \u v -> Vertex u v 0 u v white]
  <*> paint r WorldAdditive rimVertex rimLight
  <*> paint r OverlayReplace defaultVertexShader bright
  <*> paint r OverlayReplace defaultVertexShader finish
  <*> paint r WorldDepth defaultVertexShader mirrorOpening

glass :: Optics -> View -> Texture -> [WorldDraw]
glass (Optics quad _ rim light _ _ reflection) view other =
  [ WorldDrawWith quad reflection (inputs view [other] []) identityMat4
  , draw view rim light
  ]

compose :: Optics -> View -> (Texture -> [WorldDraw]) -> [WorldDraw]
        -> Texture -> Texture -> Texture -> Texture -> Frame
compose (Optics quad aperture rim light _ _ _) view actors transparent ca da cb db =
  Frame black (through : actors cb ++ edge : transparent) []
  where
    layers = if fromSea view then [ca,da,cb,db] else [cb,db,ca,da]
    through = WorldDrawWith quad aperture (inputs view layers []) identityMat4
    edge = draw view rim light

black :: Color
black = Color 0 0 0 1

glare :: Optics -> View -> Texture -> Frame
glare (Optics _ _ _ _ brightPass _ _) view source = Frame black []
  [OverlayBatchWith Nothing brightPass (inputs view [source] [])
      (screen ((w+3) `div` 4, (h+3) `div` 4))]
  where (w,h) = film view

expose :: Optics -> View -> (Int,Int) -> Texture -> Texture -> Frame
expose (Optics _ _ _ _ _ printPass _) view size hdr glow = Frame black []
  [OverlayBatchWith Nothing printPass (inputs view [hdr,glow] [distances]) (screen size)]
  where
    (w,h) = film view
    (x,y) = size
    -- At 1:1 every tap lands on the same centre. At 2:1 the four
    -- samples are exact texel centres, with tone mapping before averaging.
    spacing a b = 0.5 * (recip (fromIntegral a) - recip (fromIntegral b))
    distances = Vec4 (spacing x w) (spacing y h) 0 0

-- The same curve is sampled in the plane of the cut and swept into a
-- luminous fringe. Its lower edge is just under the swell.
radius :: S.Scalar l s -> S.Scalar l s
radius a = 0.97 + 0.111*sin (3*a+0.62*clock) + 0.075*cos (5*a-0.89*clock)
          + 0.033*sin (10*a+1.8*clock) + 0.014*sin (19*a+1.47*clock)

hit :: S.F l Float
hit = portalIntersection (S.v3 (S.x eye) (S.y eye) z) ray (S.v4 0 0 1 0)
  where z = S.w (S.uniform 4) * S.maxE 1e-5 (abs (S.z eye))

cutField :: S.F l Vec2 -> S.F l Float
cutField xy =
  let p = xy / S.v2 9 12
  in radius (S.atan2E (S.y p) (S.x p + 1e-8)) - S.norm p

interior :: S.F l Float
interior = cutField (S.xy (eye + S.scale hit ray))

opening :: FragmentShader
opening = depthComposite (perspectiveDepth nearClip farClip hit) interior id

-- Some lights travel through the opening. A particle on the opposite
-- side is visible only when the same camera ray goes through the cut.
hiddenByCut :: S.F l Bool
hiddenByCut = BoolBinary Both
  (Compare Less (S.w (S.uniform 4)*S.z InterpolatedPosition) 0)
  (BoolBinary EitherTrue (Compare LessEqual hit 0) (Compare LessEqual interior 0))


-- In the reflection we only need the distance to the cut itself:
-- all reflected sea creatures are on this side of the opening.
mirrorOpening :: FragmentShader
mirrorOpening = MaskedDepthFragmentShader (Compare LessEqual interior 0)
  (perspectiveDepth nearClip farClip hit) (SampleAt Texture0 InterpolatedUV)

rimVertex :: VertexShader
rimVertex = SurfaceVertexShader $
  let a = S.x VertexUV * turn
      r = radius a + (S.y VertexUV-0.5)*0.24
      p = S.v3 (9*r*cos a) (12*r*sin a) (0.019*S.w (S.uniform 4))
  in VertexOutputs (Transform (Homogeneous p)) VertexUV VertexColor p
       VertexNormal VertexPosition VertexNormal VertexExtra

rimLight :: FragmentShader
rimLight = FragmentShader $
  let u = S.x InterpolatedUV * turn
      v = S.y InterpolatedUV - 0.5
      pulse = 0.58+0.42*cos (7*u + 1.71*clock + 0.9*sin (11*u-clock))
      knot = abs (v-0.17*sin (13*u+1.6*clock))
      line = exp (-84*abs v) + pulse*exp (-77*knot)
      fog = exp (-10*abs v)
      energy = 8*line + 0.85*fog
      pigment = S.mix (S.v3 0.19 0.87 1.6) (S.v3 1.8 0.64 0.07) (S.smoothstep (-0.28) 0.07 v)
  in S.rgba (S.scale energy pigment) (0.38 + 0.56*pulse)

bright :: FragmentShader
bright = FragmentShader $
  let pixel = S.v2 (1/S.w (S.uniform 1)) (1/S.w (S.uniform 2))
      tap i j = SampleAt Texture0 (InterpolatedUV + pixel*S.v2 i j)
      average = 0.25 * (tap (-1) (-1) + tap 1 (-1) + tap (-1) 1 + tap 1 1)
  in S.rgba (S.clamp 0 5 (S.xyz average - 0.62)) 1

finish :: FragmentShader
finish = FragmentShader $
  let p = InterpolatedUV
      offset = p-0.5
      falloff = S.dot offset offset
      sampleAt i j = S.xyz (SampleAt Texture1 (p + S.v2 (i*0.006) (j*0.011)))
      glow = 0.26*sampleAt 0 0
           + 0.125*(sampleAt 1 0 + sampleAt (-1) 0 + sampleAt 0 1 + sampleAt 0 (-1))
           + 0.06*(sampleAt 2 2 + sampleAt (-2) 2 + sampleAt 2 (-2) + sampleAt (-2) (-2))
      vignette = 0.86 - 0.62*falloff
      spacing = S.xy (S.uniform 5)
      sampleFilm x y =
        let color = S.xyz (SampleAt Texture0 (p + spacing*S.v2 x y))
            radiance = S.scale vignette (color + 0.175*glow)
        in S.filmic radiance
      negative = 0.25*(sampleFilm (-1) (-1) + sampleFilm 1 (-1) + sampleFilm (-1) 1 + sampleFilm 1 1)
      result = negative ** (1/2.2)
      grain = S.fract (52.982 * S.fract (S.dot (S.xy FragmentCoordinates) (S.v2 0.06711 0.005838))) - 0.5
  in S.rgba (result + S.splat (grain*0.009)) 1
