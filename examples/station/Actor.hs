-- | A woman on the platform and her impatient reflection. Both are made
-- from the very same set of resident meshes.
module Actor (Actor, withActor, actors) where

import Actor.Form
import Actor.Blocking
import Actor.Costume
import qualified GameIO.Animation as A
import GameIO.Graphics
import qualified GameIO.Graphics.Program as P
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S

data Actor = Actor !(P.Program Parameters) ![(Part, Mesh)] !(A.Anim (Pose,Pose))

data Parameters = Parameters
  { jointModel :: !Mat4
  , eyeAndTime :: !Vec4
  , weather :: !Vec4
  , gestures :: !Vec4
  }

-- One layout ties each projection to its use in both shader stages.
bindings :: P.Bindings Parameters (VertexShader, FragmentShader)
bindings = stages <$> P.parameterMat4 jointModel <*> P.parameter eyeAndTime
                  <*> P.parameter weather <*> P.parameter gestures
  where
    stages matrix camera rain movement =
      (performance matrix camera rain movement, lanterns camera rain movement)

withActor :: Renderer -> (Actor -> IO a) -> IO a
withActor r use = do
  score <- either (fail . show) pure choreography
  P.withProgram r WorldDepth bindings $ \material ->
    let sew done [] = use (Actor material done score)
        sew done (part:rest) = upload r (costume part) $ \mesh -> sew ((part,mesh):done) rest
    in sew [] [minBound..maxBound]

actors :: Actor -> Mat4 -> Vec3 -> Float -> Float -> Float -> [WorldDraw]
actors (Actor material parts score) view (Vec3 ex ey ez) seconds train wet =
  [ P.programDraw material mesh view (params side pose part)
  | (side,pose) <- [(1,woman),(-1,reflection)], (part,mesh) <- parts ]
  where
    (woman,reflection) = A.sample (realToFrac seconds) score
    params side pose part = Parameters (place pose part) (Vec4 ex ey ez seconds)
        (Vec4 side train wet (gust pose)) (expression pose)

-- Position data is resident. The two extra scalars are an eyelid's closing
-- displacement, or the flexibility along the grain of hair or clothing.
performance :: P.Mat4Slot -> UniformSlot -> UniformSlot -> UniformSlot -> VertexShader
performance matrix camera rain controls = SurfaceVertexShader $
  letVertex (P.uniformMat4 matrix) $ \model ->
  letVertex (S.w VertexColor) $ \family ->
  letVertex (S.x VertexExtra) $ \bend ->
  letVertex (S.w (Uniform camera)*pi/12) $ \phase ->
  let wind = S.w (Uniform rain)
      blink = S.x (Uniform controls)
      -- The far lashes lose their stand-off as the face turns into
      -- profile. They would otherwise project beyond the bridge of the nose.
      toCamera = S.unit (S.xyz (Uniform camera)-S.xyz (MatrixVector model (S.v4 0 0 0 1)))
      eyeNormal = S.unit (S.xyz (MatrixVector model (S.rgba VertexNormal 0)))
      hidden = 1-S.smoothstep 0 0.18 (S.dot eyeNormal toCamera)
      crease = flex blink - S.scale (0.82*hidden) VertexNormal
      billow = S.scale (bend*wind) $
        S.v3 (-0.89+0.68*sin (phase*7-1.63*bend))
             (1.91*sin (phase*9-1.97*bend+S.y VertexExtra+S.x (Uniform rain)*0.78))
             (1.27*cos (phase*5-1.33*bend))
      tug = S.scale (bend*wind) $
        S.v3 (-2.1+1.6*sin (phase*9-3*bend)) (1.7*sin (phase*13-4*bend))
             (1.4*cos (phase*7-2*bend))
      has finish = Compare Less (abs (family-FloatLiteral (finishCode finish))) 0.11
      curl = S.w (Uniform controls)
      flex weight = S.scale weight (S.v3 bend (S.y VertexExtra) 0)
      swing = S.scale bend (S.v3 (0.47*sin (phase*14+S.x (Uniform rain))) 0 0)
      movement =
        S.choose (has Liner) crease $
        S.choose (has Cornea) crease $
        S.choose (has Fingertip) (flex curl) $
        S.choose (has Knit) billow $
        S.choose (has Lips) (flex (1-S.smoothstep 0 0.68 curl)) $
        S.choose (has Pendant) swing tug
  in letVertex (MatrixVector model (Homogeneous (VertexPosition+movement))) $ \world ->
     VertexOutputs (Transform world) VertexUV VertexColor (S.xyz world)
       (S.xyz (MatrixVector model (S.rgba VertexNormal 0))) VertexPosition VertexNormal VertexExtra

iris :: UniformSlot -> S.F l Vec3
iris controls =
  letExpr (S.x InterpolatedUV-0.455-S.y (Uniform controls)) $ \u ->
  letExpr (S.y InterpolatedUV+0.085+S.z (Uniform controls)) $ \v ->
  letExpr (S.norm (S.v2 (u*4.95) v)) $ \r ->
  let dropAt x y size = 1-S.smoothstep (size-0.04) size (S.norm (S.v2 (u*4.95-x) (v-y)))
      inside = S.mix (S.v3 0.039 0.022 0.068) (S.v3 0.93 0.52 0.19)
                 (S.smoothstep 0.04 0.62 (-v)*S.smoothstep 0.26 0.54 r*(1-S.smoothstep 0.63 0.78 r))
      paper = S.mix (S.v3 0.68 0.61 0.69) (S.v3 1.02 0.96 0.89) (S.smoothstep (-0.31) 0.27 (-v))
      pupil = S.mix inside paper (S.smoothstep 0.77 0.86 r)
  in pupil + S.scale (dropAt 0.23 0.18 0.206+dropAt (-0.32) (-0.29) 0.113) (S.v3 1.8 1.77 1.68)

lanterns :: UniformSlot -> UniformSlot -> UniformSlot -> FragmentShader
lanterns camera rain controls = FragmentShader $
  letExpr (S.unit InterpolatedNormal) $ \normal ->
  letExpr (S.unit (S.xyz (Uniform camera)-InterpolatedPosition)) $ \view ->
  letExpr (S.choose (Compare Less (S.dot view normal) 0) (-normal) normal) $ \n ->
  letExpr (S.w InterpolatedColor) $ \family ->
  letExpr (S.x (Uniform rain)) $ \side ->
  letExpr (S.y (Uniform rain)) $ \train ->
  letExpr (S.z (Uniform rain)) $ \wet ->
  letExpr (S.saturate (1-S.dot n view)) $ \edge ->
  letExpr (S.dot n (S.v3 (0.83*side) 0.48 0.28)) $ \key ->
  letExpr (S.dot n (S.v3 (-0.72*side) 0.68 (-0.14))) $ \moon ->
  letExpr (S.xyz InterpolatedColor) $ \cloth ->
  let match f = S.saturate (1-abs (family-FloatLiteral (finishCode f)))
      other = (1-side)/2
      dusk = S.v3 0.49 0.52 0.73
      honey = S.v3 1.0 0.77 0.49
      steel = S.v3 0.39 0.78 1.14
      trim = match Brass
      silk = match Tresses
      skinLight = match Complexion + match Fingertip
      diffuse = S.mix dusk (S.v3 0.92 0.89 0.92) (0.62*S.smoothstep (-0.03) 0.06 key+0.30*S.saturate key)
      warm = S.smoothstep 0.34 0.97 key * train
      ribbon = S.y n + 0.051*sin (S.x InterpolatedSourcePosition*2.1)
      sheen = S.smoothstep 0.09 0.31 ribbon*(1-S.smoothstep 0.32 0.47 ribbon)
      base = cloth*(diffuse + S.scale (0.057*skinLight + 0.21*warm) honey
                             + S.scale (0.31*S.saturate moon) steel)
      spec = S.scale (sheen*silk*(0.096+0.098*wet)+trim*(0.13+0.74*S.saturate key**9)) (S.v3 0.57 0.73 1.02)
      outline = S.scale ((0.11+0.53*train)*edge*edge*S.smoothstep 0.1 0.58 key) honey
              + S.scale (edge*edge*(0.14+0.49*S.saturate moon)) steel
      lit = S.scale (0.94-0.14*skinLight-0.039*match Fingertip) (base+spec+outline)
      exposed = S.mix lit cloth (match Liner + match Lips) + S.scale (match Pendant*0.94) cloth
  in letExpr (S.branch (Compare Greater (match Cornea) 0.5) (iris controls) exposed) $ \colour ->
     let cyan = S.scale (S.dot colour (S.v3 0.51 0.39 0.1)) (S.v3 0.47 0.94 1.19)
         blue = S.mix (cyan+S.v3 0.009 0.029 0.059)
                 (S.scale (S.x colour) (S.v3 0.061 0.38 0.87)) (match Knit)
     in S.rgba (S.mix colour blue (other*0.88)) 1
