module Tidal.Pilot (Pilot, dress, flight, wingTips) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT)
import Flight
import GameIO.Graphics
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import qualified GameIO.Motion as M
import Tidal.Core

data Pilot = Pilot !Material ![Mesh]

-- A hinge at each shoulder and wrist. Local X is mirrored in the geometry,
-- so the rotations change sign but surface normals do not need reflecting.
joints :: Float -> Float -> [M.Transform]
joints phase bank = M.identityTransform : concatMap arm [-1,1]
  where
    arm side =
      [ joint (Vec3 (side*0.13) 0.14 (-0.12)) (side*(0.24+0.36*sin phase)-0.12*bank)
      , joint (Vec3 (side*0.82) 0.18 0.01) (side*(-0.35+0.29*sin (phase-1.3)))
      ]
    joint root angle = M.Transform root (M.rotationZ angle) (Vec3 1 1 1)

skeleton :: Either M.MotionError M.Rig
skeleton = M.makeRig (zipWith M.JointSpec parents (joints 0 0))
  where
    parents = Nothing : map (Just . M.Joint) [0,1,0,3]

placement :: Shot -> Mat4
placement shot = translateMat4 (position shot) `multiplyMat4`
  rollPitchYaw (shotBank shot) (shotPitch shot) (atan2 (shotVx shot) (-shotVz shot))

poseAt :: Shot -> Int -> Mat4
poseAt shot = placePart
  where
    models = do
      rig <- skeleton
      M.modelMatrices <$> M.makePose rig (joints (shotFlap shot) (shotBank shot))
    placePart index = case models >>= getJoint index of
      Left _ -> placement shot
      Right local -> placement shot `multiplyMat4` local
    getJoint index matrices = let joint = M.Joint index in
      maybe (Left (M.UnknownJoint joint)) Right (M.jointMatrix matrices joint)

wingTips :: Shot -> (Vec3,Vec3)
wingTips shot = (tip 2 (-1), tip 4 1)
  where
    limb = poseAt shot
    tip i s = point (limb i) (quill s 0 1 0.5)

dress :: Renderer -> ContT a IO Pilot
dress r = do
  _ <- either (liftIO . fail . show) pure skeleton
  material <- paint r WorldDepth cloth illumination
  parts <- traverse (upload r) (body : concatMap (\s -> [elbow s, primaries s]) [-1,1])
  pure (Pilot material parts)

flight :: Pilot -> View -> Shot -> Texture -> [WorldDraw]
flight (Pilot finish meshes) view shot behind = zipWith place [0..] meshes
  where
    limb = poseAt shot
    place index mesh = WorldDrawWith mesh finish (inputs view [behind] (mat4Columns (limb index))) (matrix view)

ink, vermilion, gold, porcelain, hair, coal :: Color
ink = Color 0.018 0.009 0.014 0
coal = Color 0.048 0.021 0.030 0
vermilion = Color 0.54 0.014 0.009 0.06
gold = Color 0.97 0.42 0.073 0.36
porcelain = Color 0.72 0.62 0.49 0.19
hair = Color 0.94 0.81 0.68 0.19

body :: [Patch]
body =
  [ oval 18 13 (Vec3 0 0.04 0) (Vec3 0.189 0.23 0.292) ink
  , oval 20 15 (Vec3 0 0.31 (-0.21)) (Vec3 0.155 0.18 0.174) coal
  , oval 22 12 (Vec3 0 0.37 (-0.193)) (Vec3 0.172 0.151 0.182) hair
  , oval 20 9 (Vec3 0 0.296 (-0.341)) (Vec3 0.129 0.081 0.069) ink
  , oval 12 6 (Vec3 0 0.258 (-0.401)) (Vec3 0.024 0.05 0.013) gold
  , oval 20 9 (Vec3 0 0.197 (-0.11)) (Vec3 0.218 0.093 0.207) vermilion
  , oval 14 9 (Vec3 0 0.1 0.234) (Vec3 0.081 0.101 0.042) gold
  , oval 14 8 (Vec3 0 (-0.129) 0.133) (Vec3 0.161 0.054 0.166) gold
  , tube 48 5 (Vec3 0 1 0) (\u -> Vec3 (0.224*cos (turn*u)) 0.592
         (-0.18+0.224*sin (turn*u))) (const 0.009) gold
  ] ++ concatMap limbs [-1,1] ++ streamers
  where
    limbs s =
      [ tube 12 5 (Vec3 0 1 0) (\u -> Vec3 (s*(0.02+0.091*u)) (0.291+0.037*u)
            (-0.414+0.038*u*u)) (\u -> 0.017*sin (pi*u)) hair
      , tube 12 6 (Vec3 0 1 0) (\u -> Vec3 (s*(0.009+0.139*u)) (0.083-0.104*u)
            (-0.303+0.086*u*u)) (const 0.017) gold
      , tube 12 9 (Vec3 1 0 0) (\u -> Vec3 (s*(0.055+0.085*u)) (-0.135-0.25*u)
            (0.118+0.48*u)) (\u -> 0.101-0.047*u) coal
      , tube 12 9 (Vec3 1 0 0) (\u -> Vec3 (s*(0.14+0.038*u)) (-0.381+0.04*u+0.08*s*u)
            (0.59+0.38*u)) (\u -> 0.06+0.019*sin (turn*u)-0.034*u) ink
      , tube 14 7 (Vec3 0 1 0) (\u -> Vec3 (s*(0.12+0.24*u)) (0.12-0.24*sin (2.28*u))
            (0.48*u-0.12)) (\u -> 0.078-0.045*u) vermilion
      , tube 12 6 (Vec3 0 0 1) (\u -> Vec3 (s*(0.12+0.19*u)) (0.31+0.205*u)
            (-0.19+0.19*u)) (\u -> 0.045*(1-u)) gold
      ] ++
      [ tube 10 4 (Vec3 1 0 0) (\u -> Vec3 (s*(0.032*i+0.084*u)) (0.39-0.07*i+0.05*sin (4*u))
          (-0.13+u*(0.52-0.05*i))) (\u -> 0.055*(1-u)) hair
      | i <- [0..4] ]
    -- Extra.xy carries normalised run and the signed flutter mode.
    streamers = [grid 42 7 $ \u v ->
      let len = if s > 0 then 2.18 else 1.6
          r = 0.168 * (1 - u**3)
          x = s*(0.065+0.46*u) + (v-0.5)*r
          y = 0.218 - 0.94*u + 0.09*sin (6.3*u)
          c = if v < 0.02 || v > 0.98 then gold else vermilion
      in VertexWithDetails (Vec3 x y (u*len-0.11)) (Vec2 u v) c (Vec3 0 0.91 0.39) (Vec2 u s)
      | s <- [-1,1]]

feather :: Vec3 -> Vec3 -> Color -> Float -> Float -> Float -> Vertex
feather p n c i u v = VertexWithDetails p (Vec2 u v) c n (Vec2 (-1) i)

elbow :: Float -> [Patch]
elbow s =
  [tube 12 7 (Vec3 0 0 1) (\u -> Vec3 (s*0.84*u) (0.18*u+0.035*sin (pi*u)) 0)
      (\u -> 0.107-0.04*u) coal
  ,tube 10 5 (Vec3 0 0 1) (\u -> Vec3 (s*0.83*u) (0.18*u+0.068) 0.041)
      (const 0.023) gold]
  ++ [grid 13 6 $ \u v ->
       let spread = (i+0.6)*0.112
           x = spread+0.195*u+(v-0.5)*0.26*(1-u*u)
           y = 0.195*spread - u*(0.57-0.20*spread) + 0.076*sin (u*pi)
           z = 0.025+u*(0.75-0.2*spread)+0.047*sin (pi*v)+0.06*cos (spread*13)
       in feather (Vec3 (x*s) y z) (Vec3 (0.67*s*(v-0.5)) 0.8 0.6)
            (if u > 0.88 then ink else vermilion) i u v
     | i <- [0..6]]

quill :: Float -> Float -> Float -> Float -> Vec3
quill s i u v = Vec3 (s*x) y z
  where
    q = i / 9
    run = u*(1-0.43*q)
    edge = (v-0.5) * (1-u*u) * 0.259
    x = run*(1.49-0.95*q) + 0.34*(1-q) * sin (pi*u) + 0.1 - edge*q
    y = (0.47-1.25*q)*u - 0.26*sin (pi*u) - edge - 0.023*q
    z = 0.09*q + (0.07+0.99*q)*u + 0.075*sin (pi*v) + 0.12*edge

primaries :: Float -> [Patch]
primaries s = coverts ++ [grid 14 6 (plume i) | i <- [0..9]]
  where
    plume i u v =
      let p = quill s i u v
          a = quill s i (u+0.01) v `minus` p
          b = quill s i u (v+0.01) `minus` p
          c | u > 0.90 && i < 4 = gold
            | u > 0.70 = ink
            | v < 0.09 = coal
            | otherwise = vermilion
      in feather p (unit (times (-s) (a `cross` b))) c i u v
    coverts =
      [ oval 12 9 (Vec3 0 0 0) (Vec3 0.16 0.105 0.15) gold
      , tube 9 5 (Vec3 0 0 1) (\u -> Vec3 (s*u*1.15) (0.175*u) 0.057)
          (\u -> 0.086*(1-u)) porcelain
      ] ++ [grid 7 4 $ \u v ->
        let Vec3 x y z = quill s i (0.48*u) v
        in feather (Vec3 x (y+0.02) (z+0.064)) (Vec3 0 0.65 0.75)
             (if u > 0.88 then gold else ink) i u v
        | i <- [0..7]]

cloth :: VertexShader
cloth = SurfaceVertexShader $
  letVertex (MakeMat4 (S.uniform 5) (S.uniform 6) (S.uniform 7) (S.uniform 8)) $ \model ->
  let u = S.maxE 0 (S.x VertexExtra)
      s = S.y VertexExtra
      phase = 9*u - 6*clock + 1.4*s
      flutter = S.scale u (S.v3 (0.19*sin phase) (0.19*cos (phase*1.35)) (0.05*sin phase))
  in letVertex (MatrixVector model (Homogeneous (VertexPosition+flutter))) $ \p ->
       VertexOutputs (Transform p) VertexUV VertexColor (S.xyz p)
         (S.xyz (MatrixVector model (S.rgba VertexNormal 0))) VertexPosition VertexNormal VertexExtra

illumination :: FragmentShader
illumination = FragmentShader $
  let p = InterpolatedPosition
      n = S.unit InterpolatedNormal
      gaze = S.unit (eye-p)
      other = 1-S.smoothstep (-0.26) 0.26 (S.z p)
      light = S.mix sun (S.unit (S.v3 (-0.16) 0.36 (-1))) other
      albedo = S.xyz InterpolatedColor
      emission = S.w InterpolatedColor
      rim = (1-S.saturate (abs (S.dot gaze n))) ** 3
      fire = S.v3 1.42 0.53 0.11
      reflected = S.saturate (S.dot (S.reflect (-light) n) gaze) ** 27
      vane = S.saturate (-S.x InterpolatedExtra)
      u = S.x InterpolatedUV
      v = S.y InterpolatedUV
      i = S.y InterpolatedExtra
      spine = abs (v - 0.49 + 0.1*sin (pi*u))
      barbs = 0.5+0.5*sin (86*u-17*spine+i)
      edge = S.smoothstep 0.29 0.5 (abs (v-0.5))
      shaft = exp (-33*spine)
      patterning = S.mix 1 (0.51+0.14*barbs+0.35*sin (i*2.1+u*5)-0.37*edge+0.37*shaft) vane
      lighting = 0.40 + 0.41*abs (S.dot light n) + 0.24*S.y n + emission
      gleam = 0.34*rim + 0.86*reflected + vane*(0.054*shaft + 0.022*barbs)
      enamel = S.scale (lighting * S.maxE 0.1 patterning) albedo + S.scale gleam fire
      -- The edge of the opening moves along the feathers. Their veins
      -- keep their shape while the material starts to transmit light.
      transmitted = S.xyz (SampleAt Texture0 (uv + S.scale 0.023 (S.xy n)))
      glass = S.v3 0.015 0.69 1.05
      opal = S.scale (0.065+0.2*rim) transmitted
           + S.scale (lighting*patterning*S.x albedo + 1.93*gleam) glass
           + S.scale (S.y albedo + 0.11*shaft*vane) (S.v3 0.78 1.3 1.54)
      glint = S.scale ((4*other*(1-other))**2) (S.v3 0.71 0.81 0.96)
  in S.rgba (S.mix enamel opal other + glint) 1
