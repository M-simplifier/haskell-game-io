module Transport
  ( Transport, Shot (..), Effect (..), Playback (..)
  , begin, operate, shot, playback, seekRevision, volume, muted, pointer, panelOpacity
  , Label (..), Box (..), Panel (..), panel, hit, boxFraction
  , loopSeconds, sceneSeconds, wrapTime, scorePosition, elapsedSeconds
  ) where

import Data.List (find)
import Data.Ratio ((%))
import Data.Word (Word64)
import GameIO.Input qualified as Pad
import GameIO.Input.Event
  ( KeyMessage (..), PointerButton (..), TimedWindowEvent (..), WindowEvent (..) )

loopSeconds :: Rational
loopSeconds = 24

wrapTime :: Rational -> Rational
wrapTime time = time - fromInteger (floor (time / loopSeconds)) * loopSeconds

sceneSeconds :: Rational -> Float
sceneSeconds = min (fromRational loopSeconds - 0.000002) . fromRational . wrapTime

scorePosition :: Int -> Rational -> Int
scorePosition rate time = floor (wrapTime time * fromIntegral rate)

elapsedSeconds :: Word64 -> Word64 -> Rational
elapsedSeconds before after
  | after > before = toInteger (after - before) % 1000000000
  | otherwise = 0

data Playback = Playing | Paused deriving (Eq, Show)

data Shot = Shot
  { shotTime :: !Rational
  , shotParallax :: !Float
  , shotRain :: !Float
  } deriving (Eq, Show)

data Effect = Quit | Fullscreen | SavePhoto !Shot deriving (Eq, Show)

data Label = Timeline | PlayPause | StepBack | StepForward | Photograph
           | Mute | Rain | Volume
  deriving (Eq, Show)

data Box = Box !Float !Float !Float !Float deriving (Eq, Show)

data Panel = Panel
  { panelBounds :: !Box
  , panelScale :: !Float
  , panelControls :: ![(Label,Box)]
  }

panel :: (Int,Int) -> Panel
panel (w,h) = Panel (Box left top right bottom) s boxes
  where
    width = fromIntegral w
    height = fromIntegral h
    s = max 0.25 (minimum [1.25, width / 428, height / 500 + 0.33])
    half = min (width / 2 - 8*s) (300*s)
    left = width / 2 - half
    right = width / 2 + half
    top = height - 97*s
    bottom = height - 13*s
    area x y u v = Box (left + x*s) (top + y*s) (left + u*s) (top + v*s)
    contentWidth = 2*half/s
    boxWidth = min 116 ((contentWidth-198)/2)
    volumeStart = contentWidth-14-boxWidth
    rainStart = volumeStart-boxWidth-10
    boxes = (Timeline, area 14 8 (contentWidth-14) 34) :
      [ (label, area x 42 (x+28) 74)
      | (label,x) <- zip [PlayPause,StepBack,StepForward,Photograph,Mute] [14,48,82,116,150]
      ] ++
      [ (Rain, area rainStart 42 (rainStart+boxWidth) 74)
      , (Volume, area volumeStart 42 (volumeStart+boxWidth) 74)
      ]

hit :: Panel -> (Int,Int) -> Maybe Label
hit layout point = fst <$> find (inside point . snd) (panelControls layout)

inside :: (Int,Int) -> Box -> Bool
inside (px,py) (Box l t r b) = x >= l && x < r && y >= t && y < b
  where
    x = fromIntegral px
    y = fromIntegral py

boxFraction :: Box -> Int -> Float
boxFraction (Box l _ r _) x = clamp01 ((fromIntegral x - l) / max 1 (r-l))

data Transport = Transport
  { shot :: !Shot
  , playback :: !Playback
  , seekRevision :: !Int
  , volume :: !Float
  , muted :: !Bool
  , pointer :: !(Maybe (Int,Int))
  , dragging :: !(Maybe Label)
  , aim :: !Float
  , updated :: !Word64
  , lastInput :: !Word64
  , pinned :: !Bool
  , padInput :: !Pad.InputState
  , activePad :: !(Maybe Pad.PadSlot)
  }

begin :: Word64 -> Rational -> Float -> Float -> Float -> Bool -> Transport
begin now time parallax rain gain silence = Transport
  { shot = Shot (wrapTime time) parallax rain
  , playback = Playing
  , seekRevision = 0
  , volume = gain
  , muted = silence
  , pointer = Nothing
  , dragging = Nothing
  , aim = parallax
  , updated = now
  , lastInput = now
  , pinned = False
  , padInput = Pad.initialInput
  , activePad = Nothing
  }

panelOpacity :: Panel -> Transport -> Float
panelOpacity layout state
  | pinned state || playback state == Paused || isOverPanel = 1
  | otherwise = clamp01 (1 - fromRational (idle - 3) / 0.6)
  where
    idle = elapsedSeconds (lastInput state) (updated state)
    isOverPanel = maybe False (`inside` panelBounds layout) (pointer state)

advance :: Word64 -> Transport -> Transport
advance stamp state = state
  { shot = next, aim = target, updated = now
  , lastInput = if controlling then now else lastInput state
  }
  where
    now = max stamp (updated state)
    dt = elapsedSeconds (updated state) stamp
    seconds = fromRational dt
    previous = shot state
    time = case playback state of
      Playing -> wrapTime (shotTime previous + dt)
      Paused -> shotTime previous
    old = shotParallax previous
    blend = realToFrac (1 - exp (-10 * fromRational dt :: Double))
    (pan, rain) = maybe (0,0) (padMotion . Pad.gamepad (padInput state)) (activePad state)
    controlling = pan /= 0 || rain /= 0
    target = if pan == 0 then aim state else clampSigned (aim state + pan * seconds)
    settled = old + blend * (aim state - old)
    next = previous
      { shotTime = time
      , shotParallax = if pan == 0 then settled else clampSigned (settled + (target - aim state))
      , shotRain = if rain == 0 then shotRain previous else clamp01 (shotRain previous + rain * seconds)
      }

operate :: (Int,Int) -> Word64 -> [TimedWindowEvent] -> Transport
        -> (Transport, [Effect], Bool)
operate extent now = go []
  where
    layout = panel extent
    go effects [] state = finish effects state
    go effects (event : rest) state =
      let atEvent = advance (min now (windowEventTimeNSec event)) state
          (next, effect) = react extent layout event atEvent
      in case effect of
        Just Quit -> finish (Quit : effects) next
        Just action -> go (action : effects) rest next
        Nothing -> go effects rest next
    finish effects state = (advance now state, reverse effects, maybe False (const True) (dragging state))

react :: (Int,Int) -> Panel -> TimedWindowEvent -> Transport -> (Transport, Maybe Effect)
react (width,_) layout event state = case windowEvent event of
  CloseRequested -> effect Quit state
  WindowFocusChanged True -> plain tracked
  WindowFocusChanged False -> plain tracked { pointer = Nothing, dragging = Nothing, activePad = Nothing }
  WindowGamepad _ _ -> case padChanges of
    [(_, Pad.InputGamepad slot change)] -> reactPad slot change tracked
    _ -> plain tracked
  WindowPointerCaptureLost -> plain state { dragging = Nothing }
  WindowPointerMoved x y ->
    let moved = touched state { pointer = Just (x,y) }
    in case dragging state of
      Just slider -> plain (slide slider x moved)
      Nothing | inside (x,y) (panelBounds layout) -> plain moved
              | otherwise -> plain moved { aim = clampSigned (camera x) }
  WindowPointerButton PointerLeft isDown x y
    | isDown ->
        let clicked = touched state { pointer = Just (x,y) }
        in case hit layout (x,y) of
          Just label -> activate label x clicked
          Nothing -> plain clicked
    | otherwise ->
        let released = touched state { pointer = Just (x,y), dragging = Nothing }
        in plain (maybe released (\label -> slide label x released) (dragging state))
  WindowPointerWheel _ dy x y ->
    plain (changeRain (fromIntegral dy / 120 * 0.12) (touched state { pointer = Just (x,y) }))
  WindowKeyChanged key | keyDown key -> keyboard key
  _ -> plain state
  where
    plain s = (s, Nothing)
    effect action s = (s, Just action)
    (input, padChanges) = Pad.reduceInput (padInput state) [event]
    tracked = state { padInput = input }
    user = touched state
    camera x = 2 * fromIntegral x / fromIntegral (max 1 (width-1)) - 1
    slide label x s = case lookup label (panelControls layout) of
      Nothing -> s
      Just box -> let fraction = boxFraction box x in case label of
        Timeline -> scrub fraction s
        Rain -> setRain fraction s
        Volume -> s { volume = fraction, muted = False }
        _ -> s
    activate label x s = case label of
      PlayPause -> plain (togglePlayback s)
      StepBack -> plain (step False s)
      StepForward -> plain (step True s)
      Photograph -> effect (SavePhoto (shot s)) s
      Mute -> plain s { muted = not (muted s) }
      _ -> plain (slide label x s { dragging = Just label })
    changedGain delta s = s { volume = clamp01 (volume s + delta), muted = False }
    keyboard key = case keyVirtual key of
      27 -> effect Quit user
      37 -> plain (step False user)
      39 -> plain (step True user)
      38 -> plain (changeRain 0.1 user)
      40 -> plain (changeRain (-0.1) user)
      107 -> plain (changedGain 0.05 user)
      109 -> plain (changedGain (-0.05) user)
      187 -> plain (changedGain 0.05 user)
      189 -> plain (changedGain (-0.05) user)
      _ | keyRepeated key -> plain state
      32 -> plain (togglePlayback user)
      36 -> plain (seek 0 user)
      65 -> plain user { aim = 0 }
      72 -> plain user { pinned = not (pinned user) }
      77 -> plain user { muted = not (muted user) }
      80 -> effect (SavePhoto (shot user)) user
      82 -> plain (setRain 1 user)
      122 -> effect Fullscreen user
      _ -> plain state

touched :: Transport -> Transport
touched state = state { lastInput = updated state }

-- The first controller used owns the scene until it disconnects or the window
-- loses focus. Track neutral samples on the other slots so any can take over.
reactPad :: Pad.PadSlot -> Pad.PadChange -> Transport -> (Transport, Maybe Effect)
reactPad slot edge state
  | not (Pad.padConnected next), activePad state == Just slot = (state { activePad = Nothing }, Nothing)
  | Pad.padReady next, maybe True (== slot) (activePad state)
  , padMotion next /= (0,0) || any (`Pad.buttonPressed` edge) stationButtons =
      applyPad edge (touched state { activePad = Just slot })
  | otherwise = (state, Nothing)
  where
    next = Pad.padAfter edge

stationButtons :: [Pad.PadButton]
stationButtons = [Pad.PadA, Pad.PadLeft, Pad.PadRight, Pad.PadLB, Pad.PadRB, Pad.PadX, Pad.PadY]

-- Rates per second. Squaring the stick's magnitude gives finer control around
-- neutral, while the signed difference of the triggers lets them cancel.
padMotion :: Pad.PadState -> (Float,Float)
padMotion pad = (horizontal * abs horizontal, 0.6 * (Pad.rightTrigger pad - Pad.leftTrigger pad))
  where (horizontal, _) = Pad.leftStick pad

applyPad :: Pad.PadChange -> Transport -> (Transport, Maybe Effect)
applyPad edge state = (framed, photo)
  where
    pressed button = Pad.buttonPressed button edge
    toggled = if pressed Pad.PadA then togglePlayback state else state
    moved
      | pressed Pad.PadLB /= pressed Pad.PadRB =
          let offset = if pressed Pad.PadRB then 1 else -1
          in seek (shotTime (shot toggled) + offset) toggled { playback = Paused, dragging = Nothing }
      | pressed Pad.PadLeft /= pressed Pad.PadRight =
          step (pressed Pad.PadRight) toggled { dragging = Nothing }
      | otherwise = toggled
    framed = if pressed Pad.PadY then moved { aim = 0 } else moved
    photo = if pressed Pad.PadX then Just (SavePhoto (shot framed)) else Nothing

togglePlayback :: Transport -> Transport
togglePlayback state = state
  { playback = case playback state of Playing -> Paused; Paused -> Playing
  , dragging = Nothing
  }

seek :: Rational -> Transport -> Transport
seek time state = state
  { shot = (shot state) { shotTime = wrapTime time }
  , seekRevision = seekRevision state + 1
  }

step :: Bool -> Transport -> Transport
step forward state = seek (frame % stepRate) (state { playback = Paused })
  where
    position = fromInteger stepRate * shotTime (shot state)
    frame = if forward then floor position + 1 else ceiling position - 1

scrub :: Float -> Transport -> Transport
scrub fraction state = seek (frame % stepRate) state { playback = Paused }
  where
    loopFrames = round (loopSeconds * fromInteger stepRate)
    frame = min (loopFrames - 1) (round (fraction * fromInteger loopFrames))

stepRate :: Integer
stepRate = 60

setRain :: Float -> Transport -> Transport
setRain amount state = state { shot = (shot state) { shotRain = clamp01 amount } }

changeRain :: Float -> Transport -> Transport
changeRain delta state = setRain (shotRain (shot state) + delta) state

clamp01 :: Float -> Float
clamp01 = max 0 . min 1

clampSigned :: Float -> Float
clampSigned = max (-1) . min 1
