-- | Voice gain on the output timeline. One consumer renders a snapshot
-- while control threads can replace the destination of the next span.
module GameIO.Audio.Gain
  ( Gain, initial, jump, ramp, level, at, constantLevel, commit
  ) where

import Data.Word (Word64)

-- Only an immediate edit changes the epoch. Even a jump back to the
-- same value must supersede a packet that is still being rendered.
data Gain = Gain !Word64 !Segment

data Segment
  = Hold !Float
  | Line !Float !Float !Int !Int  -- origin, destination, length, elapsed
  deriving (Eq)

initial :: Float -> Gain
initial = Gain 0 . Hold

jump :: Float -> Gain -> Gain
jump value (Gain epoch _) = Gain (epoch + 1) (Hold value)

-- The caller validates the level and nonnegative duration. Repeated
-- requests for the same line do not keep pushing its endpoint away.
ramp :: Float -> Int -> Gain -> Gain
ramp target duration gain@(Gain epoch segment)
  | duration == 0 = jump target gain
  | Line _ end frames _ <- segment, end == target, frames == duration = gain
  | Hold value <- segment, value == target = gain
  | otherwise = Gain epoch (Line (level gain) target duration 0)

level :: Gain -> Float
level gain = at gain 0

constantLevel :: Gain -> Maybe Float
constantLevel (Gain _ (Hold value)) = Just value
constantLevel _ = Nothing

-- | Offset zero is the last committed level. The first new output frame
-- uses offset one. Evaluate from the original endpoints, never by adding
-- a Float step to the last sample or to a rounded packet endpoint.
at :: Gain -> Int -> Float
at (Gain _ (Hold value)) _ = value
at (Gain _ (Line start end frames elapsed)) offset
  | offset >= frames - elapsed = end
  | otherwise =
      let index = elapsed + offset
          weighted x n = realToFrac x * fromIntegral n :: Double
      in realToFrac ((weighted start (frames - index) + weighted end index) / fromIntegral frames)
{-# INLINE at #-}

-- | Publish the frames actually mixed. A new target arriving during
-- rendering begins at the last sample of the old line. A hard edit
-- (including one followed by a ramp) owns its own starting point.
commit :: Int -> Gain -> Gain -> Gain
commit count played@(Gain old segment) current@(Gain epoch requested)
  | old /= epoch || count == 0 = current
  | Hold _ <- segment = current
  | requested == segment = Gain epoch (advance segment)
  | Line _ target frames _ <- requested =
      Gain epoch (Line (at played count) target frames 0)
  | otherwise = current
  where
    advance (Line start end frames elapsed)
      | count >= frames - elapsed = Hold end
      | otherwise = Line start end frames (elapsed + count)
    advance constant = constant
