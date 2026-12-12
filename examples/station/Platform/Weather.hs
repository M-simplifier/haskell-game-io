module Platform.Weather (Rain, seed, shower, vapour) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT(..))
import GameIO.Graphics
import GameIO.Graphics.Aperture (linearDepth)
import GameIO.Graphics.Atmosphere qualified as A
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import Platform.Stage

data Rain = Rain Mesh (P.Program View) InstanceCount

seed :: Renderer -> ContT a IO Rain
seed r = Rain
  <$> upload r (panel teal (Vec3 0 0 0) (Vec3 1 0 0) up)
  <*> ContT (P.withProgram r WorldAdditive ((\s -> (falling s,droplets)) <$> filmBindings))
  <*> either (liftIO . fail . show) pure (instanceCount 19600)

shower :: Rain -> View -> [WorldDraw]
shower (Rain mesh rain n) v =
  [P.programField rain mesh n (matrix v) v | wetness v > 0]

falling :: Slots -> VertexShader
falling slots = SurfaceVertexShader $
  let h i =
        let f n = UnsignedBinary MultiplyU n (UnsignedLiteral 0x9e3779b1)
            j = UnsignedBinary Xor InstanceIndex (UnsignedLiteral i)
            k = UnsignedBinary Xor (f j) (UnsignedBinary RightShift (f j) (UnsignedLiteral 16))
        in UnsignedFloat (f k) / 4294967296
      -- A shorter, denser curtain under the leaking platform eaves,
      -- a second sheet behind the line. Whole falls close the loop.
      group = UnsignedBinary ModuloU InstanceIndex (UnsignedLiteral 11)
      eaves = S.choose (Compare Less (UnsignedFloat group) 2) 1 0
      dropLength = (0.053 + 0.149*h 12)*(1-0.36*eaves)
      period = 24 + S.floorE (h 101*13)
      fall = S.fract (h 824 + (clock slots)*period/24)
      x = S.mix (18*h 56 - 9) (6*h 56-3.07) eaves
      z = S.mix (-1.3-13*h 29) (0.93-3.89*h 29) eaves
      y = S.mix (5.2-6.52*fall) (3.19-3.28*fall) eaves
      gust = 0.09+0.16*(light slots)+0.022*sin (tau*(clock slots)/8)
      width = (0.0041+0.0068*h 405)*(1-0.41*eaves)
      base = S.v3 (x+(3.15-y)*gust+S.x VertexPosition*width) y z
      p = base + S.scale (S.y VertexPosition*dropLength) (S.v3 (negate gust) 1 0)
      d = S.norm (p-(eye slots))
      rail = S.dot p (S.xyz (Uniform (normalToLine slots)))
      awning = 1-S.smoothstep (-1.14) 0.15 rail
      cover = S.mix (0.036+0.964*awning) 1 (S.smoothstep 4 8 d)
      brightness = (wet slots)*cover*(0.081 + 0.95*(h 45 ** 3)) * S.smoothstep 2.35 4 d
      shade = S.mix (S.v3 0.34 0.63 0.99) (S.v3 1.35 0.72 0.33) (light slots)
  in VertexOutputs (Transform (Homogeneous p)) VertexUV (S.rgba shade brightness) p
       VertexNormal VertexPosition VertexNormal VertexExtra

droplets :: FragmentShader
droplets = FragmentShader $
  let tinting = S.xyz InterpolatedColor
      tip = 1-abs (2*S.y InterpolatedUV - 1)
      edge = 1-abs (2*S.x InterpolatedUV - 1)
  in S.rgba tinting (S.w InterpolatedColor*tip*edge)

-- Depth clips both the light under the far roof and the headlamp beam.
-- A single field integrates the two without building cone geometry.
vapour :: Slots -> TextureSlot -> FragmentShader
vapour slots depthMap = FragmentShader $
  let p = InterpolatedUV
      sight = S.xyz (Uniform (lensAxis slots))
        + S.scale (2*S.x p-1) (S.xyz (Uniform (acrossFilm slots)))
        + S.scale (1-2*S.y p) (S.xyz (Uniform (upFilm slots)))
      depth = linearDepth nearClip farClip (S.x (SampleAt depthMap p))
      end = eye slots + S.scale (S.minE 19 depth) sight
      tracks = S.xyz (Uniform (alongLine slots))
      across = S.xyz (Uniform (normalToLine slots))
      front = S.scale (travel slots) tracks - 2.67*across + S.v3 0 0.77 0
      spot = A.Spotlight front (negate tracks) (S.v3 73 32 10) 1.1 0.972 0.82
      cycleTime = tau * (clock slots) / 24
      field direction point =
        let x = S.dot point tracks
            y = S.y point
            z = S.dot point across
            fog = S.noise2 (S.v2 (x*0.53+0.26*sin (cycleTime*3)) (y+0.72*z+0.57*cos cycleTime))
            pier = S.v3 (5.6*(S.fract (x/5.6)-0.5)) (y-3.41) (z+5.88)
            lamp = S.v3 (5.1*(S.fract ((x-4.6)/5.1+0.5)-0.5)) (y-2.33) (z+0.48)
            glow q radius = 1/(radius+S.dot q q)
            beam = A.spotScattering spot 0.49 direction point
            crossing = S.smoothstep 1.2 5 x * (1-S.smoothstep 0.2 1.78 y)
                       * exp (negate (abs (1.6+z)))
            plume = S.scale (crossing*(0.28+0.94*(light slots))) (S.v3 0.089 0.17 0.37)
            cool = S.scale (glow pier 0.21) (S.v3 0.037 0.127 0.278)
            hot = S.scale (glow lamp 0.085) (S.mix (S.v3 0.39 0.18 0.046) (S.v3 0.06 0.25 0.45) (moonTime slots))
        in A.scatteringSample (0.003+(wet slots)*0.015*fog) (cool+plume+hot+beam)
      air = case A.marchSteps 16 of
              Just quality -> A.marchVolume quality field (eye slots) end
              Nothing -> mempty
  in S.rgba (S.emitted air) 1
