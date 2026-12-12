-- | A pane carries its own light. A field of droplets hangs in world
-- space. The thickness of the glass photograph acts as a displacement
-- map for the camera negative behind it.
module Lens (Lens, withLens, beads, develop) where

import Control.Exception (bracket)
import GameIO.Graphics
import GameIO.Graphics.Program (Program, withProgram, programField)
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Graphics.Transparency
import Platform.Stage qualified as Stage

data Photograph = Photograph Texture Texture Vec4 Vec4

data Lens = Lens (Screen Photograph) Mesh InstanceCount (Program Stage.View)

withLens :: Renderer -> (Lens -> IO a) -> IO a
withLens renderer use = do
  let corner u v = Vertex 0 0 0 u v (Color 1 1 1 1)
  mesh <- either (fail . show) pure $
    meshData [corner 0 0, corner 1 0, corner 1 1, corner 0 1] [0,1,2,0,2,3]
  count <- either (fail . show) pure (instanceCount 4200)
  withScreen renderer filterPass $ \film ->
    bracket (createMesh renderer mesh) (destroyMesh renderer) $ \quad ->
    withProgram renderer WorldAdditive drops $ \light ->
      use (Lens film quad count light)
  where
    drops = (\slot -> (meniscus slot, glints slot)) <$> parameter exposure
    exposure v = Vec4 (Stage.seconds v) (Stage.wetness v) (Stage.pulse v) 0
    filterPass = printFilm <$> sampler (\(Photograph t _ _ _) -> t)
                           <*> sampler (\(Photograph _ t _ _) -> t)
                           <*> parameter (\(Photograph _ _ v _) -> v)
                           <*> parameter (\(Photograph _ _ _ v) -> v)

beads :: Lens -> (Int,Int) -> Float -> Float -> Float -> Frame
beads (Lens _ mesh count light) size t parallax rain =
  Frame (Color 0 0 0 0)
    [programField light mesh count (Stage.matrix v) v | rain > 0] []
  where v = Stage.camera size t parallax rain

-- Each drop has its own rate. An integral number of journeys around
-- the pane keeps its place and its velocity continuous at the cut.
meniscus :: UniformSlot -> VertexShader
meniscus controls = SurfaceVertexShader $
  let seed k = S.noise2 (S.v2 (UnsignedFloat InstanceIndex) k)
      phase = (S.x (Uniform controls)) / 24
      size = seed 12
      running = S.choose (Compare Less size 0.89) 0 1
      cycles = 1 + S.floorE (seed 15 * 3)
      path = phase * cycles + seed 5
      drift = path + 0.012 * sin (Stage.tau * (3*path + seed 8))
      progress = S.fract drift
      fall = S.mix (seed 7) progress running
      edge = -0.65 + 3.04*seed 2
      origin = 3.15 - 3.6*fall
      -- At first contact the drop closest to the hands is lifted.
      -- An expanding circle reaches the rest, each at its own instant.
      distance = S.norm (S.v2 (edge*0.89) (origin-1.4))
      age = S.maxE 0 ((S.x (Uniform controls)) - 10.55 - distance*1.43)
      rise = S.smoothstep 0 0.46 age * (1-running)
      back = S.smoothstep 19.1 22.4 (S.x (Uniform controls))
      weight = rise*(1-back)
      bright = S.smoothstep 0.66 0.99 (seed 24)
      star = weight * bright * (1-S.smoothstep 3.1 4.5 age)
      driftUp = (0.04+0.12*seed 23)*age*age
      swirl = 0.04 * sin (4*age+7*edge) + 0.03*age*sin (edge*2)
      trail = 1 + 18*running*seed 19
      radius = (0.0013 + 0.0065*size*size)*(1+2.4*star)
      q = S.v2 (2*S.x VertexUV-1) ((trail+1)*S.y VertexUV-1)
      z = edge + radius*S.x q + (1-back)*rise*swirl +
           0.007*running*sin (Stage.tau*(2*path + seed 14))
      y = origin + radius*S.y q + weight*driftUp
      p = S.v3 (0.46*z) y z
      -- Hide the turnover from the bottom to the top of the pane.
      envelope = S.mix 1 (S.smoothstep 0 0.12 (S.minE progress (1-progress)))
                       running
      mist = 1 - (1-running) * (S.smoothstep 16.6 19.1 (S.x (Uniform controls))
                               - S.smoothstep 22.4 23.96 (S.x (Uniform controls)))
      strength = S.y (Uniform controls) * mist * envelope * S.smoothstep 0 0.28 (z+0.65)
      tint = S.v4 (seed 3) strength trail star
  in VertexOutputs (Transform (Homogeneous p)) q tint p VertexNormal VertexPosition VertexNormal VertexExtra

glints :: UniformSlot -> FragmentShader
glints controls = FragmentShader $
  let a = S.x InterpolatedColor
      strength = S.y InterpolatedColor
      trail = S.z InterpolatedColor
      q = InterpolatedUV
      x = S.x q + 0.15*sin (0.72*S.y q)*a
      y = S.y q
      r = S.norm (S.v2 x y)
      lens = 1 - S.smoothstep 0.58 1 r
      rim = S.maxE 0 (1-abs (r-0.72)*5)
      spec = S.maxE 0 (1-2.1*S.norm (q-S.v2 (-0.26) 0.38))
      wick = S.maxE 0 (1-abs x*3) * S.smoothstep 0 0.75 y
           * (1 - S.smoothstep 0 1 (y/trail))
      star = S.w InterpolatedColor
      rays = S.maxE 0 (1-r) ** 2 * (0.4 + exp (-70 * abs (x*y)))
      weight = S.mix (0.28*lens + 0.08*wick + 0.08*rim) rays star * strength
      cold = S.v3 0.42 0.72 1.1
      warm = S.v3 1.75 0.82 0.2
      flash = S.z (Uniform controls)
      light = S.mix cold warm (S.saturate (a*a*0.52 + 0.76*flash))
      glint = S.scale ((2.4*spec + 0.53*rim + 0.04) * (0.22+a+flash)) light
      pin = S.scale (0.5+2.9*a) (S.v3 0.58 1.36 2.8)
  in accumulate (S.mix glint pin star) weight

develop :: Lens -> (Int,Int) -> Float -> Float -> Float -> Texture -> Texture -> Frame
develop (Lens film _ _ _) size@(w,h) t parallax rain behind drops =
  screen film size (Photograph behind drops settings point)
  where
    v = Stage.camera size t parallax rain
    Vec4 x y _ d = transformVec4 (Stage.matrix v) (Vec4 0 1.4635 0 1)
    point = Vec4 ((x/d+1)*0.5) ((y/d+1)*0.5) (recip (fromIntegral w)) (recip (fromIntegral h))
    settings = Vec4 t 0 0 (fromIntegral w / fromIntegral (max 1 h))

printFilm :: TextureSlot -> TextureSlot -> UniformSlot -> UniformSlot -> FragmentShader
printFilm source pane control marks = FragmentShader $
  let uv = InterpolatedUV
      state = Uniform control
      t = S.x state
      pixel = S.v2 (S.z (Uniform marks)) (S.w (Uniform marks))
      centre = S.xy (Uniform marks)
      delta = uv - centre
      range = S.norm (S.v2 (S.w state*S.x delta) (S.y delta))
      -- A wave runs down the pane when the two hands meet.
      elapsed = t-10.55
      pulse = S.smoothstep 0 0.12 elapsed * (1-S.smoothstep 0.22 2.3 elapsed)
      wave = S.scale (0.0018*pulse*sin (93*range-13*elapsed) *
                exp (-20*abs (range - 0.33*elapsed))) (S.unit delta)
      film = SampleAt pane uv
      tap i j = S.w (SampleAt pane (uv + pixel*S.v2 i j))
      slope = S.v2 (tap 1 0 - tap (-1) 0) (tap 0 1 - tap 0 (-1))
      bend = S.scale 0.016 (S.v2 (S.x slope / S.w state) (S.y slope))
      -- Keep edges from wrapping across the frame when the glass bends.
      address = S.clamp (0.5*pixel) (1-0.5*pixel) (uv + bend + wave)
      rgb = S.maxE 0 (S.xyz (SampleAt source address))
      negative = S.through (resolve film) (rgb ** 2.2)
      colour = S.maxE 0 negative ** (1/2.2)
      offset = uv - 0.5
      vignette = 1.024 - 0.40*S.dot offset offset
      grain = S.fract (52.982 * S.fract (S.dot (S.xy FragmentCoordinates)
          (S.v2 0.06711 0.005838) + 0.17*S.floorE (t*24))) - 0.5
      printColour = S.scale vignette colour + S.splat (0.010*grain)
  in S.rgba printColour 1
