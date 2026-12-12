module Flight
  ( Lens (..), Shot (..), shotAt
  , Controls (..), neutral, Flight, launch, steer, pose
  , tickHz, duration
  ) where

import Numeric.Natural (Natural)

data Lens = Chase | Orbit | Reverse | Side | Follow
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- Metres, seconds and radians. Flight is along -Z. Right bank, turning
-- right and looking up are positive. The wing phase is unwrapped.
data Shot = Shot
  { shotSeconds :: !Float
  , shotX :: !Float, shotY :: !Float, shotZ :: !Float
  , shotVx :: !Float, shotVy :: !Float, shotVz :: !Float
  , shotBank :: !Float, shotPitch :: !Float, shotFlap :: !Float
  , shotYawTrim :: !Float, shotPitchTrim :: !Float, shotZoom :: !Float
  , shotLens :: !Lens
  } deriving (Eq, Show)

tickHz :: Integer
tickHz = 120

duration :: Rational
duration = 20

-- The current carries us along the strait. Steering adds a sprung
-- displacement with momentum, including when the membrane changes sides.
data Controls = Controls { rudder :: !Float, lift :: !Float }
  deriving (Eq, Show)

neutral :: Controls
neutral = Controls 0 0

data Axis = Axis !Float !Float
  deriving (Eq, Show)

data Flight = Flight !Float !Axis !Axis !Float !Float
  deriving (Eq, Show)

launch :: Flight
launch = Flight 0 (Axis 0 0) (Axis 0 0) 0 0

steer :: Natural -> Controls -> Flight -> Flight
steer n (Controls horizontal vertical) (Flight _ x y roll flutter) =
  Flight (fromIntegral n / fromInteger tickHz) x' y' roll' flutter'
  where
    dt = 1 / fromInteger tickHz
    x' = spring 5.4 horizontal x
    y' = spring 3.2 vertical y
    spring reach input (Axis offset velocity) =
      let target = reach * clamp (-1) 1 input
          acceleration = 29 * (target - offset) - 9 * velocity
          velocity' = velocity + dt * acceleration
      in Axis (offset + velocity' * dt) velocity'
    Axis _ dx = x'
    Axis _ dy = y'
    targetRoll = 0.54 * horizontal + 0.024 * dx
    roll' = roll + (targetRoll - roll) * (12 * dt)
    flutter' = flutter + dt * (max 0 dy * 0.65 + abs dx * 0.22)

pose :: Rational -> Flight -> Flight -> Shot
pose fraction (Flight t a b r f) (Flight t' a' b' r' f') =
  base
    { shotX = shotX base + x, shotY = shotY base + y
    , shotVx = shotVx base + dx, shotVy = vy
    , shotBank = clamp (-1.1) 1.1 (shotBank base + mix r r')
    , shotPitch = atan2 vy 12
    , shotFlap = shotFlap base + mix f f'
    }
  where
    mix p q = p + realToFrac fraction * (q - p)
    blend (Axis p v) (Axis q w) = (mix p q, mix v w)
    (x,dx) = blend a a'
    (y,dy) = blend b b'
    vy = shotVy base + dy
    base = shotAt (mix t t')

-- The camera department can sample the same unpiloted route without a
-- clock. Position and tangent agree on both sides of every knot.
shotAt :: Float -> Shot
shotAt t = Shot t x y (120 - 12*t) vx vy (-12) bank (atan2 vy 12)
  (5.2*t + 0.9*sin (1.7*t)) 0 0 1 Chase
  where
    Axis x vx = track t
      [ (0, -14, 1.5), (2, -9, 4.2), (5, 5, 0.9), (8, -4, -1)
      , (10, 0, 4.1), (13, 6, -0.5), (16, -1, -3), (20, -6, 2) ]
    Axis y vy = track t
      [ (0, 2, 0.3), (2, 1, -1.6), (5, -5, 0.4), (8, -2, 0.4)
      , (10, 0, 1.9), (13, 2, -0.7), (16, -2, 0.5), (20, 5, 1.5) ]
    bank = 0.097 * vx + 0.08 * sin (1.8*t)

track :: Float -> [(Float,Float,Float)] -> Axis
track t ((start, p, v) : rest@((end, q, w) : _))
  | t >= end = track t rest
  | otherwise = Axis (p + u * (a + u * (b + u*c))) ((a + u * (2*b + u*3*c)) / len)
  where
    len = end - start
    u = clamp 0 1 ((t - start) / len)
    a = len * v
    b = 3 * (q - p) - len * (2*v + w)
    c = len * (v + w) - 2 * (q - p)
track _ [(_,p,v)] = Axis p v
track _ [] = Axis 0 0

clamp :: Float -> Float -> Float -> Float
clamp lo hi = max lo . min hi
