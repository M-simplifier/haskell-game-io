-- | Depth-aware lighting for a perspective view. Keep the source in linear
-- RGB. Apply this before bloom and tone mapping and draw titles afterwards.
module GameIO.Graphics.Relief
  ( Look(..), daylight
  , ContactMode(..), Relief, withRelief, withReliefMode, relief, reliefFrame
  , withStableRelief, stableReliefBindings
  , ReliefInput(..), reliefBindings, reliefBindingsFor
  ) where

import GameIO.Graphics
import GameIO.Graphics.Compositor (Recipe, colorOf, depthOf)
import GameIO.Graphics.Program (mapInputs)
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

-- | Art direction, in world units and linear RGB. All controls may change
-- per frame. Match 'perspectiveMat4' exactly, including the vertical angle.
-- Invalid projections or nonfinite settings bypass the effect.
data Look = Look
  { nearClip :: !Float
  , farClip :: !Float
  , verticalFov :: !Float      -- ^ Radians.
  , contactRadius :: !Float    -- ^ World units. Zero disables contact shading.
  , contactStrength :: !Float  -- ^ Clamped to [0,1].
  , hazeStart :: !Float        -- ^ Forward distance at which the air begins.
  , hazeDensity :: !Float      -- ^ Extinction per world unit.
  , hazeColor :: !Vec3         -- ^ Distant surface colour.
  , sunUV :: !Vec2             -- ^ Top-left origin. May lie outside the view.
  , sunColor :: !Vec3
  , shaftStrength :: !Float    -- ^ Zero disables the sun gather.
  , shaftDistance :: !Float    -- ^ At this distance the veil reaches half strength.
  } deriving (Eq, Show)

-- | Near, far, vertical field of view. The defaults assume metre-scale scenery.
daylight :: Float -> Float -> Float -> Look
daylight n f angle = Look
  { nearClip = n, farClip = f, verticalFov = angle
  , contactRadius = 1.2, contactStrength = 0.72
  , hazeStart = 12, hazeDensity = 0.012, hazeColor = Vec3 0.52 0.68 0.91
  , sunUV = Vec2 0.64 0.23, sunColor = Vec3 1 0.74 0.4
  , shaftStrength = 0.32, shaftDistance = 35
  }

newtype Relief = Relief (Screen ReliefInput)

-- | How to interpret depth differences across a pair of samples.
data ContactMode
  = BroadContact -- ^ Original shading. Includes steps up to 'contactRadius'.
  | TightContact -- ^ Fade the whole pair across a depth break. Useful for thin silhouettes.
  deriving (Eq, Show)

-- | Acquire once per renderer. No intermediate texture or history is owned.
-- Uses 'BroadContact' to keep existing scenes unchanged.
withRelief :: Renderer -> (Relief -> IO a) -> IO a
withRelief renderer = withReliefMode renderer BroadContact

-- | Select the contact calculation when creating the screen program.
-- This does not change the inputs, number of texture reads or pass count.
withReliefMode :: Renderer -> ContactMode -> (Relief -> IO a) -> IO a
withReliefMode renderer mode use = withScreen renderer (reliefBindingsFor mode) (use . Relief)

-- | Keep contact shading within two pixels per axis, even at close range.
-- A dense, fixed neighbourhood follows moving edges without the separated
-- marks of a sparse search. Broad recesses get less shade. Uses 20 adjacent
-- depth reads instead of 16 spread over a larger area. No history or extra pass.
withStableRelief :: Renderer -> (Relief -> IO a) -> IO a
withStableRelief renderer use = withScreen renderer stableReliefBindings (use . Relief)

-- | Read both attachments of one layer. Use a full-size colour target for
-- the result. Subsequent passes needing depth should keep reading the source.
relief :: Relief -> (Int, Int) -> Look -> k -> Recipe k Frame
relief fx size look key = reliefFrame fx size look <$> colorOf key <*> depthOf key

-- | Supply colour and depth separately, in that order. Both inputs and
-- the destination must cover the same pixel grid.
reliefFrame :: Relief -> (Int, Int) -> Look -> Texture -> Texture -> Frame
reliefFrame (Relief fx) size look rgb depth =
  screen fx size (ReliefInput size look rgb depth)

-- | Input to the standalone screen program, in 'reliefFrame' argument order.
data ReliefInput = ReliefInput !(Int, Int) !Look !Texture !Texture

data Parameters = Parameters
  { sceneColour :: !Texture
  , sceneDepth :: !Texture
  , projection :: !Vec4
  , footprint :: !Vec4
  , atmosphere :: !Vec4
  , source :: !Vec4
  , radiance :: !Vec4
  }

-- | The same declarations used by 'withRelief', for tools that compile
-- shaders or manage their own 'Screen'.
reliefBindings :: Bindings ReliefInput FragmentShader
reliefBindings = reliefBindingsFor BroadContact

-- | Standalone bindings for the program selected by 'withReliefMode'.
reliefBindingsFor :: ContactMode -> Bindings ReliefInput FragmentShader
reliefBindingsFor = bindings . Sparse

-- | Standalone screen program used by 'withStableRelief'.
stableReliefBindings :: Bindings ReliefInput FragmentShader
stableReliefBindings = bindings Dense

data Kernel = Sparse ContactMode | Dense

bindings :: Kernel -> Bindings ReliefInput FragmentShader
bindings mode = mapInputs prepare $
  shader mode <$> sampler sceneColour <*> sampler sceneDepth
              <*> parameter projection <*> parameter footprint
              <*> parameter atmosphere <*> parameter source <*> parameter radiance

prepare :: ReliefInput -> Parameters
prepare (ReliefInput (width,height) look rgb depth)
  | width > 0, height > 0, Right _ <- perspectiveMat4 angle aspect n f
  , pitch > 0, ratio > 0, all finite values =
      Parameters rgb depth (Vec4 n ratio pitch aspect)
        (Vec4 (recip w) (recip h) (positive radius) (min 1 (positive strength)))
        (Vec4 hr hg hb (positive density)) (Vec4 u v (positive start) (positive distance))
        (Vec4 sr sg sb (positive shafts))
  | otherwise = Parameters rgb depth (Vec4 1 1 1 1) (Vec4 1 1 0 0)
      (Vec4 0 0 0 0) (Vec4 0 0 0 1) (Vec4 0 0 0 0)
  where
    Look n f angle radius strength start density (Vec3 hr hg hb)
      (Vec2 u v) (Vec3 sr sg sb) shafts distance = look
    w = fromIntegral width
    h = fromIntegral height
    aspect = w/h
    pitch = 2*tan (angle/2)/h
    ratio = n/f
    positive = max 0
    finite a = not (isNaN a || isInfinite a)
    values = [pitch,radius,strength,start,density,hr,hg,hb,u,v,sr,sg,sb,shafts,distance]

shader :: Kernel -> TextureSlot -> TextureSlot -> UniformSlot -> UniformSlot
       -> UniformSlot -> UniformSlot -> UniformSlot -> FragmentShader
shader mode rgb depth camera kernel mist sun glow = FragmentShader $
  letExpr (SampleAt rgb uv) $ \base ->
  letExpr (S.x (SampleAt depth uv)) $ \z ->
  -- Invert the perspective transform once. The CPU checked the clip
  -- planes. This form stays well conditioned near the far plane.
  letExpr (near / ((1-z) + z*ratio)) $ \eye ->
    let hit = Compare Less z 1
        surface =
          let visibility = 1 - S.branch (Compare Greater (radius*strength) 0)
                (strength * contact) 0
              scaleZ = eye/near*(1-ratio)
              contact = case mode of
                Sparse style -> occlusion style depth uv texel z scaleZ eye pitch radius
                Dense -> localContact depth uv texel z (scaleZ/pitch) (radius/(eye*pitch))
              opticalDepth = S.w air * S.maxE 0 (eye - S.z light)
          in S.mix (S.xyz air) (S.scale visibility (S.xyz base)) (exp (-opticalDepth))
        colour = S.branch hit surface (S.xyz base)
        shafts =
          let delta = S.xy light - uv
              offset = delta * S.v2 aspect 1
              lobe = recip (1 + 4*S.dot offset offset)
              reach = S.choose hit (eye / (eye + S.w light)) 1
              openings = skyFraction depth uv delta
          in S.scale (S.w beam * lobe * reach * openings) (S.xyz beam)
    in letExpr (colour + S.branch (Compare Greater (S.w beam) 0) shafts 0) $ \lit ->
         S.rgba lit (S.w base)
  where
    uv = InterpolatedUV
    near = S.x (Uniform camera)
    ratio = S.y (Uniform camera)
    pitch = S.z (Uniform camera)
    aspect = S.w (Uniform camera)
    texel = S.xy (Uniform kernel)
    radius = S.z (Uniform kernel)
    strength = S.w (Uniform kernel)
    air = Uniform mist
    light = Uniform sun
    beam = Uniform glow

-- Project a world-space radius onto the receiver. Each opposite pair
-- samples at integer offsets so an affine depth ramp cancels even with
-- nearest filtering. Ignore pairs that would straddle a screen edge.
occlusion :: ContactMode -> TextureSlot -> S.F l Vec2 -> S.F l Vec2
          -> S.F l Float -> S.F l Float -> S.F l Float -> S.F l Float
          -> S.F l Float -> S.F l Float
occlusion mode depth uv texel centre scaleZ eye pitch radius =
  letExpr (radius / (eye*pitch)) $ \pixels ->
    let extent = S.minE pixels (0.075 / S.y texel)
        pair (a,b) =
          letExpr (S.floorE (S.scale extent (S.v2 a b) + 0.5)) $ \step ->
            let delta = step * texel
                spanUV = abs (uv - 0.5) + abs delta
                inside = Compare Less (S.maxE (S.x spanUV) (S.y spanUV)) 0.5
                width = S.maxE 1 (S.dot step step) * pitch * pitch
                -- d = eye / neighbourEye - 1. The signed sine is odd in d.
                sampleD point = (centre - S.x (SampleAt depth point))*scaleZ
                slopeOf d = d / sqrt (d*d + width)
                broad point = letExpr (sampleD point) $ \d ->
                  let slope = slopeOf d
                      front = S.maxE 0 d
                      gap = eye * (front / (1+front))
                  in slope - S.maxE 0 slope * S.smoothstep (0.24*radius) radius gap
                bend = case mode of
                  BroadContact -> broad (uv+delta) + broad (uv-delta)
                  TightContact ->
                    letExpr (sampleD (uv+delta)) $ \p ->
                    letExpr (sampleD (uv-delta)) $ \q ->
                      -- One weight preserves cancellation on a tilted plane.
                      -- Bound the gap both in world units and by the actual
                      -- distance between the centre and each projected tap.
                      let gap d = eye * (abs d / S.maxE 1e-6 (1+d))
                          reach = S.minE (0.24*radius) (1.5*eye*sqrt width)
                          jump = S.maxE (gap p) (gap q)
                          keep = 1 - S.smoothstep (reach/3) reach jump
                      in keep * (slopeOf p + slopeOf q)
            in S.choose inside (S.maxE 0 (bend-0.035)) 0
        pairs = [(0.13,0), (0,0.19), (0.20,0.20), (-0.27,0.27),
                 (0.48,0.12), (0.13,-0.55), (-0.60,0.36), (0.43,0.70)]
        weight = FloatLiteral (recip (fromIntegral (length pairs)))
    in S.smoothstep 0.65 2.0 pixels * S.saturate (weight * sum (map pair pairs))

-- The 5x5 neighbourhood without its corners. Every covered lattice point
-- participates, so a thin edge cannot skip over an intervening row. Vary
-- weights, never addresses, with distance. Distances and inverse-depth
-- differences are both expressed in pixels on the receiver plane.
localContact :: TextureSlot -> S.F l Vec2 -> S.F l Vec2 -> S.F l Float
             -> S.F l Float -> S.F l Float -> S.F l Float
localContact depth uv texel centre toPixels radius =
  let pair (a,b,weight) =
        let step = S.v2 (FloatLiteral a) (FloatLiteral b) * texel
            bounds = abs (uv - 0.5) + abs step
            inside = Compare Less (S.maxE (S.x bounds) (S.y bounds)) 0.5
            squared = a*a+b*b
            extent = FloatLiteral (sqrt squared)
            coverage = S.smoothstep (extent-0.5) (extent+0.5) radius
            slope d = d / sqrt (d*d + FloatLiteral squared)
        in letExpr (S.x (SampleAt depth (uv+step))) $ \u ->
           letExpr (S.x (SampleAt depth (uv-step))) $ \v ->
           letExpr ((centre-u)*toPixels) $ \p ->
           letExpr ((centre-v)*toPixels) $ \q ->
             let both = BoolBinary Both inside (Compare Less (S.maxE u v) 1)
                 -- A single limit for all offsets keeps a depth break from
                 -- reappearing at the outer ring. Opposing slopes cancel.
                 limit = S.clamp 0.001 2.5 (0.24*radius)
                 jump = S.maxE (abs p) (abs q)
                 keep = 1 - S.smoothstep (limit/3) limit jump
                 bend = S.maxE 0 (slope p + slope q - 0.035)
             in S.choose both (FloatLiteral weight * coverage * keep * bend) 0
      pairs = [(1,0,1), (0,1,1), (1,1,0.8), (1,-1,0.8),
               (2,0,0.5), (0,2,0.5), (2,1,0.35), (2,-1,0.35),
               (1,2,0.35), (1,-2,0.35)]
      total = sum [weight | (_,_,weight) <- pairs]
  in S.saturate (sum (map pair pairs) / FloatLiteral total)

-- Only clear depth contributes. A bright wall is still an occluder.
-- Shift all strata by one sub-step per pixel to break up radial bands.
-- Keep the pattern stationary, including during offscreen replays.
skyFraction :: TextureSlot -> S.F l Vec2 -> S.F l Vec2 -> S.F l Float
skyFraction depth uv delta =
  let pixel = S.xy FragmentCoordinates
      jitter = S.fract (52.982 * S.fract (S.dot pixel (S.v2 0.06711 0.005838)))
      strata = 24 :: Int
      weight = FloatLiteral (recip (fromIntegral strata))
      sample i =
        let pos = uv + S.scale ((FloatLiteral (fromIntegral i) + jitter)*weight) delta
            edge = abs (pos - 0.5)
            inside = Compare Less (S.maxE (S.x edge) (S.y edge)) 0.5
            clear = Compare EqualF (S.x (SampleAt depth pos)) 1
        in S.choose (BoolBinary Both inside clear) 1 0
  in weight * sum (map sample [0..strata-1])
