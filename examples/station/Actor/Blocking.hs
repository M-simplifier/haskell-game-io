-- | One gesture, played against two clocks. The reflection initiates the
-- encounter and lets go first. The traveller stays pressed to the glass
-- alone until the second train passes.
module Actor.Blocking (Part(..), Pose(..), choreography, palmDepth) where

import Actor.Form
import Data.List.NonEmpty (NonEmpty(..))
import qualified GameIO.Animation as A
import GameIO.Graphics
import GameIO.Graphics.Geometry (point, rotateZMat4)

data Part = Portrait | Bodice | Skirt | ReachUpper | ReachLower | Hand
          | RestUpper | RestLower | Case
  deriving (Eq, Enum, Bounded, Show)

data Pose = Pose
  { place :: Part -> Mat4
  , expression :: !Vec4
  , gust :: !Float
  }

type Score = Either A.KeyframeError

track :: Double -> [(Double, Double)] -> Score (A.Anim Double)
track initial cues = A.keyframes A.smoothstep A.lerp ((0,initial) :| cues)

choreography :: Score (A.Anim (Pose, Pose))
choreography = do
  -- The other woman raises her arm during the first train. Both clocks
  -- pause at the same point to keep the fingertips together.
  echoTime <- track 0
    [(1.7,1.7),(4.25,8.02),(6.88,10.85),(9.4,11.18),(10.7,11.42)
    ,(12.25,12.71),(13.11,14.43),(14.26,17.26),(16.62,20.12),(21,21),(24,24)]
  reach <- track 0
    [(7.27,0),(8.42,0.36),(8.92,0.375),(9.89,0.84),(10.55,1)
    ,(15.72,1),(16.64,0.97),(17.62,0.62),(19.6,0)]
  lean <- track 0
    [(3.3,0),(4.84,-0.13),(6.73,0.17),(7.85,0.15),(10.55,0.84)
    ,(11.75,1),(13.43,1.03),(15.14,0.82),(16.28,0.94),(18.56,0.24),(21.07,0)]
  chin <- track (-0.14)
    [(2.75,-0.1),(3.46,-0.181),(4.74,0.071),(5.93,0.033),(7.09,-0.067)
    ,(8.94,-0.038),(10.34,0.012),(11.19,0.03),(12.52,-0.072)
    ,(13.49,-0.034),(14.96,0.046),(16.71,0.026),(19.92,-0.214),(23.36,-0.14)]
  turn <- track 0.43
    [(2.42,0.48),(3.74,0.68),(4.69,0.49),(6.22,0.227),(7.41,0.185)
    ,(10.33,0.16),(12.2,0.11),(14.37,0.157),(16.41,0.18),(19.91,0.46),(23.52,0.43)]
  close <- track 0
    [(1.3,0),(1.39,1),(1.59,0),(3.94,0),(4.03,1),(4.24,0)
    ,(6.65,0),(6.77,1),(6.98,0),(10.88,0),(11.41,0.12),(12.11,1)
    ,(12.88,1),(13.38,0),(16.91,0),(17.03,1),(17.32,0)
    ,(19.46,0),(19.98,1),(20.97,1),(21.59,0)]
  glance <- track 0
    [(3.01,0),(3.19,0.092),(4.75,0.06),(4.94,-0.056),(7.11,-0.055)
    ,(7.31,0.01),(8.75,0.012),(9.07,-0.053),(14.48,-0.053)
    ,(15.02,-0.092),(16.54,-0.06),(17.21,0.001),(21.27,0)]
  lookDown <- track 0.16
    [(3.11,0.16),(3.27,-0.078),(5.02,-0.074),(5.25,0),(6.14,0)
    ,(6.36,0.26),(8.71,0.27),(8.92,-0.026),(14.03,-0.026),(14.36,0.22)
    ,(16.38,0.22),(16.47,-0.08),(18.51,-0.08),(19.02,0.16)]
  -- The second woman anticipates the glance as well as the gesture.
  let beats = block <$> reach <*> lean <*> chin <*> turn <*> close <*> glance <*> lookDown
      pair t a b = (a t 1, b t (-1))
  pure $ pair <$> A.time <*> beats <*> A.warp echoTime beats

infixr 7 !*!
(!*!) :: Mat4 -> Mat4 -> Mat4
(!*!) = multiplyMat4

move :: Float -> Float -> Float -> Mat4
move x y z = translateMat4 (Vec3 x y z)

-- The palm target and the shoulder determine a circle of possible elbow
-- positions. Pick the one facing the outward, downward pole.
arm :: Float -> Vec3 -> Vec3 -> (Mat4,Mat4)
arm side shoulder wrist = (sleeve shoulder elbow, sleeve elbow wrist)
  where
    delta = wrist `minus` shoulder
    distance = max 0.01 (norm delta)
    axis = unit delta
    along = (29*29-25*25+distance*distance)/(2*distance)
    pole = Vec3 (-0.92) (-1) (side*0.41)
    bend = unit (pole `minus` times (dot pole axis) axis)
    elbow = shoulder `plus` times along axis `plus` times (sqrt (max 0 (29*29-along*along))) bend
    sleeve a b = mat4FromColumns (vec x 0) (vec y 0) (vec z 0) (vec a 1)
      where
        y = unit (b `minus` a)
        x = unit (y `cross` Vec3 0 0 1)
        z = x `cross` y
        vec (Vec3 i j k) = Vec4 i j k

-- Offset of the flattened finger pads from the wrist, in centimetres.
palmDepth :: Float
palmDepth = 4.31

-- The pressure wave reaches the platform a little after the headlight.
-- Window-by-window variations in brightness do not shake the fabric.
trainWind :: A.Anim Double
trainWind = (+) <$> passing 3.75 <*> passing 14.75
  where
    passing t = (-) <$> A.delay (t-0.23) (rise 1.02) <*> A.delay (t+2.48) (rise 1.58)
    rise duration = A.tween duration A.smoothstep A.lerp 0 0.58

block :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Float -> Pose
block reach lean chin turn close glance lookDown now side =
  Pose ((world !*!) . outfit) face wind
  where
    r = realToFrac reach
    l = realToFrac lean
    phase = realToFrac now*pi/12
    breath = sin (5*phase+0.19*side)
    wave = 0.36*sin (7*phase+0.7*side)
    wind = 0.82+0.21*sin (3*phase) + 0.1*wave + realToFrac (A.sample now trainWind)
    -- Each pose has its own blocking angle. Rotate the pane normal into
    -- that frame to keep their fingertips in exactly the same place.
    mirror = 0.21*(1-side)
    angle = side*atan 0.46 + mirror
    world = move (-0.53*side) 0 (0.2438*side) !*! scaleMat4 (Vec3 (side*0.01) 0.01 0.01)
          !*! rotateYMat4 (-mirror)
    spine = move (1.83*l+0.24*wave) (99+0.41*breath) 0
        !*! rotateZMat4 (-0.145*l-0.006*breath) !*! rotateYMat4 (-0.07-0.072*r)
        !*! move 0 (-99) 0
    headBase = point spine (Vec3 0 146 0)
    headTurn = realToFrac turn+0.01*wave-0.92*mirror-0.113
    headTilt = realToFrac chin+0.008*breath
    headFrame = translateMat4 headBase !*! rotateYMat4 (-headTurn) !*! rotateZMat4 headTilt !*! move 1 9 0
    shoulder h = point spine (Vec3 0 135 (h*16))
    -- The front plane of the extended fingers lies on x = 0.46 z.
    towardPane = 53*sqrt (1+0.46*0.46) - palmDepth
    contact = Vec3 (towardPane*cos angle) 130.65 (-towardPane*sin angle)
    home = Vec3 (10+0.43*breath) 85.2 (-22)
    -- Lead with the hand, let the elbow fall, then flatten against the pane.
    wrist = bezier home (Vec3 20 95 (-27)) (Vec3 32 126.1 (-25.3+23*mirror)) contact r
    lift = -2.84+2.53*smooth 0 0.73 r+0.31*smooth 0.77 1 r
    -- Start with the palm turned towards the thigh. The small hesitation
    -- halfway up shows the fingertips uncurl before the palm turns out.
    twist = -1.16+1.16*smooth 0.17 0.73 r
    palm = translateMat4 wrist !*! rotateYMat4 angle !*! rotateZMat4 lift !*! rotateYMat4 twist
    carry = Vec3 (6+1.6*l+wave) (84.1+0.21*breath) 26
    bag = translateMat4 carry !*! rotateZMat4 (0.027*wave-0.03*l)
    (raised,forearm) = arm (-1) (shoulder (-1)) wrist
    (rest,sleeve) = arm 1 (shoulder 1) carry
    face = Vec4 (realToFrac close) (realToFrac glance) (realToFrac lookDown)
                  (0.86*(1-smooth 0.28 0.86 r))
    outfit part = case part of
      Portrait -> headFrame
      Bodice -> spine
      Skirt -> identityMat4
      ReachUpper -> raised
      ReachLower -> forearm
      Hand -> palm
      RestUpper -> rest
      RestLower -> sleeve
      Case -> bag
