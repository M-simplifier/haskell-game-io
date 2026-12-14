-- | Device-independent reduction of gamepad snapshots. See 'stepPad' for
-- the neutral gate used on first sight and after an interruption.
module GameIO.Input.Gamepad
  ( PadSlot (..), PadButton (..), PadSample (..), padSample, neutralSample
  , DeadZones, deadZones, defaultDeadZones
  , PadState, noPad, padConnected, padReady, buttonHeld
  , leftStick, rightStick, leftTrigger, rightTrigger
  , PadChange, padBefore, padAfter, buttonPressed, buttonReleased
  , stepPad, stepPadWith
  ) where

import Data.Int (Int16)
import Data.Set qualified as Set
import Data.Word (Word8, Word16)

-- | Player positions, not persistent hardware identities.
data PadSlot = Pad1 | Pad2 | Pad3 | Pad4
  deriving (Eq, Ord, Show, Enum, Bounded)

data PadButton
  = PadA | PadB | PadX | PadY | PadStart | PadBack
  | PadUp | PadDown | PadLeft | PadRight | PadLB | PadRB | PadLS | PadRS
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Unfiltered sample for recording or for a custom device. Positive axes
-- point right and up. Triggers range from 0 to 255 independently.
data PadSample = PadSample
  { sampleButtons :: !(Set.Set PadButton)
  , sampleLeftStick :: !(Int16, Int16)
  , sampleRightStick :: !(Int16, Int16)
  , sampleLeftTrigger :: !Word8
  , sampleRightTrigger :: !Word8
  } deriving (Eq, Show)

padSample :: [PadButton] -> (Int16, Int16) -> (Int16, Int16) -> Word8 -> Word8 -> PadSample
padSample = PadSample . Set.fromList

neutralSample :: PadSample
neutralSample = padSample [] (0,0) (0,0) 0 0

data DeadZones = DeadZones !Word16 !Word16 !Word8 deriving (Eq, Show)

-- | Left and right radial thresholds in stick units, then a common trigger
-- threshold. Leave a nonempty range between the threshold and full travel.
deadZones :: Word16 -> Word16 -> Word8 -> Maybe DeadZones
deadZones l r t
  | l >= 32767 || r >= 32767 || t == 255 = Nothing
  | otherwise = Just (DeadZones l r t)

defaultDeadZones :: DeadZones
defaultDeadZones = DeadZones 7849 8689 30

data PadState
  = Absent
  | AwaitingNeutral
  | Ready !(Set.Set PadButton) !(Float, Float) !(Float, Float) !Float !Float
  deriving (Eq, Show)

noPad :: PadState
noPad = Absent

padConnected, padReady :: PadState -> Bool
padConnected Absent = False
padConnected _ = True
padReady Ready{} = True
padReady _ = False

buttonHeld :: PadButton -> PadState -> Bool
buttonHeld b (Ready buttons _ _ _ _) = Set.member b buttons
buttonHeld _ _ = False

-- | Radial response in the unit disc. Both axes are zero while disarmed.
leftStick, rightStick :: PadState -> (Float, Float)
leftStick (Ready _ stick _ _ _) = stick
leftStick _ = (0,0)
rightStick (Ready _ _ stick _ _) = stick
rightStick _ = (0,0)

-- | Independent travel from zero to one, rescaled outside the dead zone.
leftTrigger, rightTrigger :: PadState -> Float
leftTrigger (Ready _ _ _ t _) = t
leftTrigger _ = 0
rightTrigger (Ready _ _ _ _ t) = t
rightTrigger _ = 0

data PadChange = PadChange !PadState !PadState deriving (Eq, Show)

padBefore, padAfter :: PadChange -> PadState
padBefore (PadChange a _) = a
padAfter (PadChange _ b) = b

-- | Compare adjacent active samples. Losing a pad cancels held state
-- without firing any action bound to a physical button release.
buttonPressed, buttonReleased :: PadButton -> PadChange -> Bool
buttonPressed b (PadChange a z) = padReady a && not (buttonHeld b a) && buttonHeld b z
buttonReleased b (PadChange a z) = buttonHeld b a && padReady z && not (buttonHeld b z)

-- | Supply 'Nothing' to disconnect. After connecting, all controls must
-- first be neutral together. Start again from 'noPad' after losing focus.
-- Changes include connection and readiness, but exclude idle repeats.
stepPad :: PadState -> Maybe PadSample -> (PadState, Maybe PadChange)
stepPad = stepPadWith defaultDeadZones

stepPadWith :: DeadZones -> PadState -> Maybe PadSample -> (PadState, Maybe PadChange)
stepPadWith (DeadZones l r t) before sample =
  (after, if after == before then Nothing else Just (PadChange before after))
  where
    after = case sample of
      Nothing -> Absent
      Just (PadSample buttons a b x y)
        | padReady before || neutral -> Ready buttons u v lt rt
        | otherwise -> AwaitingNeutral
        where
          !u = radial l a
          !v = radial r b
          !lt = trigger t x
          !rt = trigger t y
          neutral = Set.null buttons && u == (0,0) && v == (0,0) && lt == 0 && rt == 0

-- Convert before squaring or taking an absolute value, even for -32768.
-- Clamp the radius, keeping the original heading at a diagonal stop.
radial :: Word16 -> (Int16, Int16) -> (Float, Float)
radial threshold (x,y)
  | radius <= zone = (0,0)
  | otherwise = (realToFrac (dx*k), realToFrac (dy*k))
  where
    dx = fromIntegral x :: Double
    dy = fromIntegral y
    zone = fromIntegral threshold
    radius = sqrt (dx*dx + dy*dy)
    k = (min 32767 radius - zone) / ((32767 - zone) * radius)

trigger :: Word8 -> Word8 -> Float
trigger threshold value
  | value <= threshold = 0
  | otherwise = fromIntegral (value - threshold) / fromIntegral (255 - threshold)
