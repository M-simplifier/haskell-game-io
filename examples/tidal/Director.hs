-- | The game defines physics, shots and control policy. Both the native
-- controls and the offline editor send the same named edits into Studio.
module Director
  ( Movie, flightDesk, example, lensName, lenses, Frame (..), frames
  , Editor, begin, operate, Effect (..), playhead, movie, currentFrame
  , paused, speed, dragging, flashing, opacity, pointer, controls, accepted
  , Button (..), rail, buttonAt, bounds, dialPositions
  ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Char (toLower)
import Data.Foldable qualified as Foldable
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Ratio ((%))
import Data.Set qualified as Set
import Data.Word (Word32, Word64)
import Flight
import GameIO.Input qualified as I
import GameIO.Replay qualified as R
import GameIO.Studio qualified as S

data Command = Rudder !Float | Lift !Float
data Rig = Rig !Lens !Float !Float !Float
data Pilot = Pilot !Controls !Flight

type Movie = S.Take Command Rig

lenses :: [Lens]
lenses = [minBound..maxBound]

lensName :: Lens -> String
lensName = map toLower . show

flightDesk :: Either S.Issue (S.Desk Command Rig)
flightDesk = do
  rate <- first S.ClockError (R.mkTickRate tickHz)
  S.desk "tidal-glass" rate duration
    [ S.Input "rudder" axis Rudder
    , S.Input "lift" axis Lift
    , S.Camera "lens" names S.Hold (\n (Rig _ y p z) -> Rig (choose n) y p z)
    , S.Camera "yaw" (S.Range "rad" (-6.3) 6.3) S.Smooth
        (\a (Rig l _ p z) -> Rig l a p z)
    , S.Camera "pitch" (S.Range "rad" (-1.3) 1.3) S.Smooth
        (\a (Rig l y _ z) -> Rig l y a z)
    , S.Camera "zoom" (S.Range "ratio" 0.58 2.4) S.Smooth
        (\a (Rig l y p _) -> Rig l y p a)
    -- Hand movements are held from receipt. Replaying a drag must never
    -- interpolate a camera move across the quiet time before it started.
    , S.Camera "hand-yaw" (S.Range "rad" (-6.3) 6.3) S.Hold
        (\a (Rig l _ p z) -> Rig l a p z)
    , S.Camera "hand-pitch" (S.Range "rad" (-1.3) 1.3) S.Hold
        (\a (Rig l y _ z) -> Rig l y a z)
    , S.Camera "hand-zoom" (S.Range "ratio" 0.58 2.4) S.Hold
        (\a (Rig l y p _) -> Rig l y p a)
    ]
  where
    names = S.Choices (fmap lensName (Chase :| [Orbit,Reverse,Side,Follow]))
    axis = S.Range "signed" (-1) 1
    choose n = case drop (round n) lenses of
      x:_ -> x
      [] -> Chase

example :: String
example = unlines
  [ "gameio-take 1 tidal-glass 120"
  , "# Go low under the fin. Steer into the light on the right."
  , "3.6 lift -0.52", "4.8 lift 0", "8.6 rudder -0.4", "9.72 rudder 0.55"
  , "10.2 rudder 0", "10.5 lift 0.6", "11.25 lift 0"
  , "# Ease the camera down to wing height and widen the view on entry."
  , "6 pitch 0", "9.7 pitch 0.14", "11.5 pitch 0"
  , "7 zoom 1", "10 zoom 0.84", "12 zoom 1"
  , "15.2 lens reverse" ]

initial :: Pilot
initial = Pilot neutral launch

step :: R.Step Command Pilot
step n events (Pilot state flight) = Pilot next (steer n next flight)
  where
    next = Foldable.foldl' applyControl state events

applyControl :: Controls -> Command -> Controls
applyControl c (Rudder x) = c {rudder = x}
applyControl c (Lift y) = c {lift = y}

data Frame = Frame
  { instant :: !Rational
  , before :: !R.Tick, after :: !R.Tick, alpha :: !Rational
  , shot :: !Shot
  } deriving (Eq, Show)

frames :: Movie -> [Rational] -> Either S.Issue [Frame]
frames film times = do
  brackets <- S.samples step initial film times
  sequence (zipWith (view film) times brackets)

rigAt :: Movie -> Rational -> Either S.Issue Rig
rigAt film t = S.direct film t (Rig Chase 0 0 1)

view :: Movie -> Rational -> R.Bracket Pilot -> Either S.Issue Frame
view film t bracket = do
  Rig lens yaw pitch zoom <- rigAt film t
  let sample a (Pilot _ x) (Pilot _ y) = pose a x y
      raw = R.interpolate sample bracket
      directed = raw {shotLens = lens, shotYawTrim = yaw, shotPitchTrim = pitch, shotZoom = zoom}
  pure (Frame t (R.beforeTick bracket) (R.afterTick bracket) (R.bracketAlpha bracket) directed)

data Effect = Quit | Save | Fullscreen deriving (Eq, Show)
data Drag = Free | Orbiting !Int !Int | Scrubbing deriving (Eq, Show)
data LensDirection = PreviousLens | NextLens

-- Keep the simulated prefix while steering. A backwards cut or an edit
-- to an already simulated tick needs a fresh cursor.
data Editor = Editor
  { movie :: !Movie, source :: !Movie, playhead :: !Rational
  , currentFrame :: !Frame, cursor :: !(R.Playback Command Pilot)
  , sampled :: !Rational
  , clock :: !Word64, waiting :: !Bool, focused :: !Bool
  , held :: !(Set.Set Word32), pads :: !(Map.Map I.PadSlot I.PadState)
  , drag :: !Drag, pointer :: !(Int,Int)
  , input :: !I.InputState, revealUntil :: !Word64, savedAt :: !(Maybe Word64)
  , thisEvent :: !Word64, accepted :: [(Word64,S.Cue)]
  }

begin :: Movie -> Rational -> Word64 -> Either S.Issue Editor
begin film t now
  | t < 0 || t > duration = Left (S.OutsideTake t)
  | otherwise = do
      (pair,playback) <- first S.ClockError (R.advancePlayback step t (start film))
      frame <- view film t pair
      pure (Editor film film t frame playback t now False True Set.empty Map.empty Free
             (-1,-1) I.initialInput (now + 2300000000) Nothing 0 [])

start :: Movie -> R.Playback Command Pilot
start film = R.startPlayback (S.takeTape film) initial

paused :: Editor -> Bool
paused e = waiting e || not (focused e) || drag e == Scrubbing

speed :: Editor -> Rational
speed e | paused e = 0
        | Set.member 0x10 (held e) = 1/4
        | otherwise = 1

dragging :: Editor -> Bool
dragging = (/= Free) . drag

opacity :: Editor -> Float
opacity e
  | paused e || dragging e = 1
  | clock e >= revealUntil e = 0
  | otherwise = let t = min 1 (fromIntegral (revealUntil e - clock e) / 350000000)
                in t*t*(3-2*t)

flashing :: Editor -> Float
flashing e = case savedAt e of
  Nothing -> 0
  Just t -> max 0 (1 - fromIntegral (clock e - t) / 400000000)

-- | Advance to each ordered host stamp before interpreting its action. Several
-- operations in one poll can therefore pause, seek, resume and steer at
-- different times. The replay sees the resulting exact scene timestamps.
operate :: (Int,Int) -> Word64 -> [I.TimedWindowEvent] -> Editor
        -> Either S.Issue (Editor,[Effect])
operate size now events e = do
  let (state, changes) = I.reduceInput (input e) events
  (updated, effects) <- foldM apply (e {accepted = []}, []) changes
  advanced <- advance now updated
  final <- sampleEditor advanced {input = state}
  pure (final {accepted = reverse (accepted final)}, reverse effects)
  where
    apply (current, effects) (I.HostStamp occurrence serial, change) = do
      advanced <- advance (min now occurrence) current
      respond size change advanced {thisEvent = serial} effects

advance :: Word64 -> Editor -> Either S.Issue Editor
advance now e
  | now <= clock e = Right e
  | next > duration = carryPadSteering e {clock = now, playhead = next - loops * duration}
  | otherwise = Right e {clock = now, playhead = next}
  where
    next = playhead e + speed e * (toInteger (now - clock e) % 1000000000)
    loops = fromInteger (floor (next / duration))

-- A pad still held across the cut may have no new native sample. Preserve
-- its steering from the first tick of the new pass, without adding a host edit.
carryPadSteering :: Editor -> Either S.Issue Editor
carryPadSteering e
  | keyControls == liveControls = Right e
  | null updates = Right e
  | otherwise = do
      film <- S.insertCues S.InputOnly updates (movie e)
      pure e {movie = film, cursor = start film, sampled = 0}
  where
    keyControls@(Controls keyX keyY) = flightControls (held e) Map.empty
    liveControls@(Controls liveX liveY) = flightControls (held e) (pads e)
    Controls startX startY = Foldable.foldl' applyControl neutral
      [R.eventValue event | event <- takeWhile ((== 1) . R.appliedTick) (R.tapeEvents (S.takeTape (movie e)))]
    carried = Controls (if liveX == keyX then startX else liveX) (if liveY == keyY then startY else liveY)
    updates = controlCues 0 1 (Controls startX startY) carried

sampleEditor :: Editor -> Either S.Issue Editor
sampleEditor e = do
  let t = playhead e
      playback = if t < sampled e then start (movie e) else cursor e
  (pair,next) <- first S.ClockError (R.advancePlayback step t playback)
  frame <- view (movie e) t pair
  pure e {cursor = next, sampled = t, currentFrame = frame}

respond :: (Int,Int) -> I.InputChange -> Editor -> [Effect] -> Either S.Issue (Editor,[Effect])
respond size change e effects = case change of
  I.InputClose -> emit Quit
  I.InputFocus focus -> keep e {focused = focus}
  I.InputCancel I.FocusLost -> edit (setFlightControls Set.empty Map.empty e {drag = Free})
  I.InputCancel I.PointerCaptureLost -> keep e {drag = Free}
  I.InputKey I.KeyPressed key ->
    let k = I.keyVirtual key
    in case k of
      0x1b -> emit Quit
      0x7a -> emit Fullscreen
      0x50 -> save e
      0x20 -> keep (toggle e)
      0x08 -> keep (restart (source e) e)
      0x52 -> keep (restart (movie e) e)
      0x09 -> edit (cycleLens NextLens e)
      0x24 -> keep (cut 0)
      0xbc -> keep (cut (playhead e - 1 / fromInteger tickHz))
      0xbe -> keep (cut (playhead e + 1 / fromInteger tickHz))
      0x30 -> edit (adjust e [("hand-yaw","0"),("hand-pitch","0"),("hand-zoom","1"),("lens","chase")])
      _ | k >= 0x31 && k <= 0x35, lens:_ <- drop (fromIntegral k - 0x31) lenses -> edit (select e lens)
        | otherwise -> edit (setFlightControls (Set.insert k (held e)) (pads e) e)
  I.InputKey I.KeyReleased key ->
    edit (setFlightControls (Set.delete (I.keyVirtual key) (held e)) (pads e) e)
  I.InputGamepad slot changePad -> do
    let state = I.padAfter changePad
        nextPads = if I.padReady state then Map.insert slot state (pads e) else Map.delete slot (pads e)
        pressed button = I.buttonPressed button changePad
    flying <- setFlightControls (held e) nextPads e
    let replaying = if pressed I.PadY then restart (movie flying) flying else flying
        transport = if pressed I.PadA || pressed I.PadStart then toggle replaying else replaying
    aimed <- case (pressed I.PadLB, pressed I.PadRB) of
      (True, False) -> cycleLens PreviousLens transport
      (False, True) -> cycleLens NextLens transport
      _ -> Right transport
    if pressed I.PadX then save aimed else keep aimed
  I.InputPointer x y -> case drag e of
    Free -> keep (reveal e {pointer = (x,y)})
    Scrubbing -> keep (scrub x e {pointer = (x,y)})
    Orbiting a b -> edit (turn (x-a) (b-y) e {drag = Orbiting x y, pointer = (x,y)})
  I.InputButton _ False _ _ -> keep e {drag = Free}
  I.InputButton I.PointerRight True x _ -> keep (scrub x e)
  I.InputButton I.PointerLeft True x y -> case buttonAt size (x,y) of
    Just Transport -> keep (toggle e)
    Just Shutter -> save e
    Just Timeline -> keep (scrub x e)
    Just (Angle lens) -> edit (select e lens)
    Nothing -> keep (reveal e {drag = Orbiting x y, pointer = (x,y)})
  I.InputWheel _ dy _ _ -> edit (magnify dy e)
  _ -> keep e
  where
    emit action = Right (e,action:effects)
    keep editor = Right (editor,effects)
    edit changeEditor = changeEditor >>= keep
    save editor = Right (reveal editor {savedAt = Just (clock editor)},Save:effects)
    restart film editor = (reveal editor) {movie = film, playhead = 0, waiting = False, held = Set.empty,
                                           cursor = start film, sampled = 0, drag = Free, accepted = []}
    toggle editor = reveal editor {waiting = not (waiting editor)}
    cut t = reveal e {playhead = max 0 (min duration t), waiting = True}
    scrub x editor = reveal editor {drag = Scrubbing, playhead = fromInteger tick / fromInteger tickHz}
      where
        (left,right,_) = rail size
        fraction = max 0 (min 1 ((fromIntegral x-left) / (right-left)))
        tick = round (realToFrac fraction * duration * fromInteger tickHz)

reveal :: Editor -> Editor
reveal e = e {revealUntil = clock e + 1900000000}

setFlightControls :: Set.Set Word32 -> Map.Map I.PadSlot I.PadState -> Editor -> Either S.Issue Editor
setFlightControls keys devices e
  | null updates = Right updatedInputs
  | otherwise = do
      updated <- record S.InputOnly updates updatedInputs
      case R.replaceFuture (S.takeTape (movie updated)) (cursor e) of
        Just next | nextTick > after (currentFrame e) -> pure updated {cursor = next}
        _ -> pure updated {cursor = start (movie updated), sampled = 0}
  where
    updatedInputs = e {held = keys, pads = devices}
    updates = controlCues (playhead e) nextTick (flightControls (held e) (pads e)) (flightControls keys devices)
    -- Playback can already have interpolated toward a future state. An
    -- input arriving now may not change either end of that earlier bracket.
    nextTick = max firstOpen (ceiling (playhead e * fromInteger tickHz))
    firstOpen
      | playhead e < instant (currentFrame e) = 1
      | otherwise = after (currentFrame e) + 1

controlCues :: Rational -> R.Tick -> Controls -> Controls -> [S.Cue]
controlCues time tick (Controls oldX oldY) (Controls nextX nextY) =
  [S.Cue time name (axisText value) (Just tick)
  | tick <= floor (duration * fromInteger tickHz)
  , (name,previous,value) <- [("rudder",oldX,nextX),("lift",oldY,nextY)]
  , previous /= value]
  where
    axisText 0 = "0"
    axisText 1 = "1"
    axisText (-1) = "-1"
    axisText value = show value

flightControls :: Set.Set Word32 -> Map.Map I.PadSlot I.PadState -> Controls
flightControls keys devices = Controls
  (axis (active [0x44,0x27]) (active [0x41,0x25]) padX)
  (axis (active [0x57,0x26]) (active [0x53,0x28]) padY)
  where
    active = any (`Set.member` keys)
    -- Keep both axes from the same lowest-numbered pad with steering input.
    Controls padX padY = Foldable.foldr choose neutral devices
    choose state rest
      | direction == neutral = rest
      | otherwise = direction
      where
        button = flip I.buttonHeld state
        (x,y) = I.leftStick state
        direction = Controls (axis (button I.PadRight) (button I.PadLeft) x)
                             (axis (button I.PadUp) (button I.PadDown) y)
    axis False False analog = analog
    axis positive negative _ = fromIntegral (fromEnum positive - fromEnum negative)

record :: S.Scope -> [S.Cue] -> Editor -> Either S.Issue Editor
record scope cues e = do
  film <- S.insertCues scope cues (movie e)
  let tagged = [(thisEvent e,cue) | cue <- reverse cues]
  pure e {movie = film, accepted = tagged ++ accepted e}

adjust :: Editor -> [(String,String)] -> Either S.Issue Editor
adjust e changes = reveal <$> record S.CameraOnly
  [S.Cue (playhead e) name value Nothing | (name,value) <- changes] e

select :: Editor -> Lens -> Either S.Issue Editor
select e lens = adjust e [("lens",lensName lens)]

cycleLens :: LensDirection -> Editor -> Either S.Issue Editor
cycleLens direction e = do
  Rig lens _ _ _ <- rigAt (movie e) (playhead e)
  let next = case direction of
        PreviousLens | lens == minBound -> maxBound
                     | otherwise -> pred lens
        NextLens | lens == maxBound -> minBound
                 | otherwise -> succ lens
  select e next

turn :: Int -> Int -> Editor -> Either S.Issue Editor
turn dx dy e = do
  Rig _ yaw pitch _ <- rigAt (movie e) (playhead e)
  let horizontal = max (-6.3) (min 6.3 (yaw + fromIntegral dx * 0.005))
      vertical = max (-1.3) (min 1.3 (pitch + fromIntegral dy * 0.004))
  adjust e [("hand-yaw",show horizontal),("hand-pitch",show vertical)]

magnify :: Int -> Editor -> Either S.Issue Editor
magnify dy e = do
  Rig _ _ _ zoom <- rigAt (movie e) (playhead e)
  adjust e [("hand-zoom", show (max 0.58 (min 2.4 (zoom * (1.1 ** (fromIntegral dy / 120))))))]

-- Same geometry for native hit testing and the letter-free transport.
data Button = Transport | Timeline | Shutter | Angle Lens deriving (Eq, Show)

bounds :: (Int,Int) -> (Float,Float,Float)
bounds (w,h) = (fromIntegral w / 2, fromIntegral h - 38*s, s)
  where
    s = max 0.16 (min 1.55 (min (fromIntegral w / 875) (fromIntegral h / 560)))

rail :: (Int,Int) -> (Float,Float,Float)
rail size = (x - 270*s, x + 270*s, y)
  where (x,y,s) = bounds size

dialPositions :: (Int,Int) -> [(Lens,Float,Float)]
dialPositions size = [(l,x + (fromIntegral (fromEnum l) - 2) * 39*s, y - 42*s) | l <- lenses]
  where (x,y,s) = bounds size

controls :: (Int,Int) -> [(Button,Float,Float)]
controls size = [(Transport,x-305*s,y),(Shutter,x+305*s,y)] ++
                [(Angle lens,a,b) | (lens,a,b) <- dialPositions size]
  where (x,y,s) = bounds size

buttonAt :: (Int,Int) -> (Int,Int) -> Maybe Button
buttonAt size (px,py) = case nearby of
  button:_ -> Just button
  [] | x >= left - 10*s && x <= right + 10*s && abs (y-line) <= 17*s -> Just Timeline
     | otherwise -> Nothing
  where
    x = fromIntegral px
    y = fromIntegral py
    (left,right,line) = rail size
    (_,_,s) = bounds size
    nearby = [button | (button,a,b) <- controls size, (x-a)*(x-a) + (y-b)*(y-b) <= 361*s*s]
