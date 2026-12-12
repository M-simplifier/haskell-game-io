-- | The game defines physics, shots and keyboard policy. Both the native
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
    next = Foldable.foldl' apply state events
    apply c (Rudder x) = c {rudder = x}
    apply c (Lift y) = c {lift = y}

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

-- The timeline is part of the editor. Editing a simulation track, a cut
-- backwards or a loop invalidates the cursor. A lens switch does not.
data Editor = Editor
  { movie :: !Movie, source :: !Movie, playhead :: !Rational
  , currentFrame :: !Frame, cursor :: !(R.Playback Command Pilot)
  , sampled :: !Rational
  , clock :: !Word64, waiting :: !Bool, focused :: !Bool
  , held :: !(Set.Set Word32), drag :: !Drag, pointer :: !(Int,Int)
  , input :: !I.InputState, revealUntil :: !Word64, savedAt :: !(Maybe Word64)
  , thisEvent :: !Word64, accepted :: [(Word64,S.Cue)]
  }

begin :: Movie -> Rational -> Word64 -> Either S.Issue Editor
begin film t now
  | t < 0 || t > duration = Left (S.OutsideTake t)
  | otherwise = do
      (pair,playback) <- first S.ClockError (R.advancePlayback step t (start film))
      frame <- view film t pair
      pure (Editor film film t frame playback t now False True Set.empty Free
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
  final <- sampleEditor ((advance now updated) {input = state})
  pure (final {accepted = reverse (accepted final)}, reverse effects)
  where
    apply (current, effects) (I.HostStamp occurrence serial, change) =
      respond size change (advance (min now occurrence) current {thisEvent = serial}) effects

advance :: Word64 -> Editor -> Editor
advance now e
  | now <= clock e = e
  | next > duration = e {clock = now, playhead = next - loops * duration}
  | otherwise = e {clock = now, playhead = next}
  where
    next = playhead e + speed e * (toInteger (now - clock e) % 1000000000)
    loops = fromInteger (floor (next / duration))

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
  I.InputCancel I.FocusLost -> edit (setKeys Set.empty e {drag = Free})
  I.InputCancel I.PointerCaptureLost -> keep e {drag = Free}
  I.InputKey I.KeyPressed key ->
    let k = I.keyVirtual key
    in case k of
      0x1b -> emit Quit
      0x7a -> emit Fullscreen
      0x50 -> save
      0x20 -> keep (toggle e)
      0x08 -> keep (restart (source e))
      0x52 -> keep (restart (movie e))
      0x09 -> edit (cycleLens e)
      0x24 -> keep (cut 0)
      0xbc -> keep (cut (playhead e - 1 / fromInteger tickHz))
      0xbe -> keep (cut (playhead e + 1 / fromInteger tickHz))
      0x30 -> edit (adjust e [("hand-yaw","0"),("hand-pitch","0"),("hand-zoom","1"),("lens","chase")])
      _ | k >= 0x31 && k <= 0x35, lens:_ <- drop (fromIntegral k - 0x31) lenses -> edit (select e lens)
        | otherwise -> edit (setKeys (Set.insert k (held e)) e)
  I.InputKey I.KeyReleased key -> edit (setKeys (Set.delete (I.keyVirtual key) (held e)) e)
  I.InputPointer x y -> case drag e of
    Free -> keep (reveal e {pointer = (x,y)})
    Scrubbing -> keep (scrub x e {pointer = (x,y)})
    Orbiting a b -> edit (turn (x-a) (b-y) e {drag = Orbiting x y, pointer = (x,y)})
  I.InputButton _ False _ _ -> keep e {drag = Free}
  I.InputButton I.PointerRight True x _ -> keep (scrub x e)
  I.InputButton I.PointerLeft True x y -> case buttonAt size (x,y) of
    Just Transport -> keep (toggle e)
    Just Shutter -> save
    Just Timeline -> keep (scrub x e)
    Just (Angle lens) -> edit (select e lens)
    Nothing -> keep (reveal e {drag = Orbiting x y, pointer = (x,y)})
  I.InputWheel _ dy _ _ -> edit (magnify dy e)
  _ -> keep e
  where
    emit action = Right (e,action:effects)
    keep editor = Right (editor,effects)
    edit changeEditor = changeEditor >>= keep
    save = Right (reveal e {savedAt = Just (clock e)},Save:effects)
    restart film = (reveal e) {movie = film, playhead = 0, waiting = False, held = Set.empty,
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

setKeys :: Set.Set Word32 -> Editor -> Either S.Issue Editor
setKeys keys e
  | null updates = Right e {held = keys}
  | otherwise = do
      updated <- record S.InputOnly updates e
      pure updated {held = keys, cursor = start (movie updated), sampled = 0}
  where
    updates = concat [axis "rudder" [0x44,0x27] [0x41,0x25], axis "lift" [0x57,0x26] [0x53,0x28]]
    axis track plus minus
      | value keys == value (held e) = []
      | nextTick > floor (duration * fromInteger tickHz) = []
      | otherwise = [S.Cue (playhead e) track (show (value keys)) (Just nextTick)]
      where
        value set = active plus set - active minus set
        active codes set = fromEnum (any (flip Set.member set) codes)
    -- Playback can already have interpolated toward a future state. An
    -- input arriving now may not change either end of that earlier bracket.
    nextTick = max firstOpen (ceiling (playhead e * fromInteger tickHz))
    firstOpen
      | playhead e < instant (currentFrame e) = 1
      | otherwise = after (currentFrame e) + 1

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

cycleLens :: Editor -> Either S.Issue Editor
cycleLens e = do
  Rig lens _ _ _ <- rigAt (movie e) (playhead e)
  select e (if lens == maxBound then minBound else succ lens)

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
