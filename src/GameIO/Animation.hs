-- | Sample and combine animations on a caller-supplied clock, in seconds.
module GameIO.Animation
  ( Anim
  , sample
  , fromFunction
  , time
  , warp
  , retime
  , delay
  , Easing
  , easing
  , applyEasing
  , linear
  , smoothstep
  , spring
  , lerp
  , tween
  , KeyframeError (..)
  , keyframes
  ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Lazy qualified as Map

-- | An animation can be sampled at any time and in any order. The
-- 'Applicative' instance samples every input at the same time.
newtype Anim a = Anim (Double -> a)

instance Functor Anim where
  fmap f (Anim value) = Anim (f . value)

instance Applicative Anim where
  pure = Anim . const
  Anim f <*> Anim value = Anim (\seconds -> f seconds (value seconds))

-- | Sample at the given time in seconds.
sample :: Double -> Anim a -> a
sample seconds (Anim value) = value seconds

-- | Make a procedural animation. The function receives the sample time,
-- including signed and nonfinite inputs, unmodified.
fromFunction :: (Double -> a) -> Anim a
fromFunction = Anim

-- | The sample time in seconds, as an animation.
time :: Anim Double
time = fromFunction id

-- | Sample the second animation at the time supplied by the first.
-- A clock can hold, reverse, or jump as the outer time moves forward.
warp :: Anim Double -> Anim a -> Anim a
warp clock value = fmap (`sample` value) clock

-- | Transform the sample time before evaluating the animation.
retime :: (Double -> Double) -> Anim a -> Anim a
retime clock = warp (fromFunction clock)

-- | Shift an animation later by the given seconds. A negative shift
-- advances it. The animation defines its own behavior before zero.
delay :: Double -> Anim a -> Anim a
delay seconds = retime (subtract seconds)

-- | A curve from normalized time to interpolation weight.
newtype Easing = Easing (Double -> Double)

-- | Define the curve's value for time strictly inside @(0,1)@. Its
-- output is passed to the interpolator as-is, allowing overshoot.
easing :: (Double -> Double) -> Easing
easing = Easing

-- | Evaluate an easing curve. Fractions at or below zero give zero.
-- Fractions at or above one give one. NaN gives zero.
applyEasing :: Easing -> Double -> Double
applyEasing (Easing curve) fraction
  | not (fraction > 0) = 0
  | fraction >= 1 = 1
  | otherwise = curve fraction

linear :: Easing
linear = easing id

-- | Cubic easing with zero slope at both endpoints.
smoothstep :: Easing
smoothstep = easing (\fraction -> fraction * fraction * (3 - 2 * fraction))

-- | A decaying oscillation. It goes past the target, comes back a
-- little, and settles with zero slope at the end.
spring :: Easing
spring = easing (\fraction -> 1 - (1 - fraction) ^ (4 :: Int) * cos (2 * pi * fraction))

-- | Interpolate two scalars. Equal values stay fixed. Weights outside
-- @[0,1]@ extrapolate.
lerp :: Double -> Double -> Double -> Double
lerp weight from to
  | weight == 0 = from
  | weight == 1 = to
  | from == to = from
  | otherwise = (1 - weight) * from + weight * to

-- | Interpolate from the first value at zero seconds to the second at
-- the given duration. Outside that span, hold the nearest endpoint.
-- Nonpositive and nonfinite durations switch to the second value at
-- zero. A NaN sample returns the first value.
tween :: Double -> Easing -> (Double -> a -> a -> a) -> a -> a -> Anim a
tween seconds curve blend from to = fromFunction at
  where
    duration
      | seconds > 0 && finite seconds = seconds
      | otherwise = 0
    at elapsed
      | isNaN elapsed || elapsed < 0 = from
      | elapsed >= duration = to
      | elapsed == 0 = from
      | otherwise = blend (applyEasing curve (elapsed / duration)) from to

-- | Invalid key time, with the zero-based index of the offending key.
-- 'NonIncreasingKeyTime' also carries the previous and current time.
data KeyframeError
  = NonFiniteKeyTime !Int
  | NonIncreasingKeyTime !Int !Double !Double
  deriving (Eq, Show)

-- | Interpolate between strictly ascending, finite key times in seconds.
-- The same easing and interpolator apply to every interval. At a key and
-- beyond either end, the exact authored value is used. NaN samples the
-- first value. Validation and indexing take linear time, and sampling
-- takes logarithmic time in the number of keys.
keyframes :: Easing -> (Double -> a -> a -> a) -> NonEmpty (Double, a) -> Either KeyframeError (Anim a)
keyframes curve blend keys@((firstTime, firstValue) :| rest)
  | not (finite firstTime) = Left (NonFiniteKeyTime 0)
  | otherwise = do
      checkTimes 1 firstTime rest
      let track = Map.fromDistinctAscList (NonEmpty.toList keys)
      pure (fromFunction (at track))
  where
    checkTimes _ _ [] = Right ()
    checkTimes !index previous ((current, _) : remaining)
      | not (finite current) = Left (NonFiniteKeyTime index)
      | current <= previous = Left (NonIncreasingKeyTime index previous current)
      | otherwise = checkTimes (index + 1) current remaining

    at track seconds
      | isNaN seconds || seconds <= firstTime = firstValue
      | otherwise = case Map.lookupLE seconds track of
          Just (start, from)
            | seconds == start -> from
            | otherwise -> case Map.lookupGT seconds track of
                Just (end, to) -> blend (applyEasing curve (fractionWithin start end seconds)) from to
                Nothing -> from
          Nothing -> firstValue

-- An interval between finite keys can be wider than the largest Double.
fractionWithin :: Double -> Double -> Double -> Double
fractionWithin start end seconds
  | isInfinite duration = (seconds / 2 - start / 2) / (end / 2 - start / 2)
  | otherwise = (seconds - start) / duration
  where
    duration = end - start

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)
