-- | Fixed-step simulation driven by exact, session-relative seconds.
module GameIO.Replay
  ( Tick
  , TickRate
  , mkTickRate
  , ticksPerSecond
  , tickTime
  , nominalTick
  , Step
  , ReplayError (..)
  , Applied (..)
  , Tape
  , emptyTape
  , tapeFromEvents
  , tapeFromApplied
  , insertApplied
  , tapeRate
  , tapeEvents
  , Live
  , startLive
  , advanceLive
  , liveTick
  , liveBracket
  , liveTape
  , Playback
  , startPlayback
  , replaceFuture
  , advancePlayback
  , seek
  , Bracket
  , beforeTick
  , beforeState
  , afterTick
  , afterState
  , bracketAlpha
  , interpolate
  , hostTimeSince
  , windowEventSince
  , SampleRate
  , mkSampleRate
  , sampleAtOrBefore
  , sampleAtOrAfter
  , sampleAtTick
  , secondsAtSample
  ) where

import Data.Foldable (toList, traverse_)
import Data.Foldable qualified as Foldable
import Data.List (sortOn)
import Data.Ratio ((%))
import Data.Sequence (Seq, ViewL (..), (><), (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word64)
import GameIO.Input.Event (TimedWindowEvent (windowEventTimeNSec))
import Numeric.Natural (Natural)

type Tick = Natural

newtype TickRate = TickRate Natural deriving (Eq, Show)

data ReplayError
  = InvalidTickRate !Integer
  | InvalidSampleRate !Integer
  | NegativeTime !Rational
  | ClockReversed !Rational !Rational
  | EventAheadOfClock !Rational !Rational
  | TickBeforeEvent !Tick !Tick
  | BeforeHostOrigin !Word64 !Word64
  | SampleIndexOverflow !Integer
  deriving (Eq, Show)

mkTickRate :: Integer -> Either ReplayError TickRate
mkTickRate hz
  | hz <= 0 = Left (InvalidTickRate hz)
  | otherwise = Right (TickRate (fromInteger hz))

ticksPerSecond :: TickRate -> Natural
ticksPerSecond (TickRate hz) = hz

-- | Time immediately after applying this tick. Tick zero is the initial state.
tickTime :: TickRate -> Tick -> Rational
tickTime (TickRate hz) number = toInteger number % toInteger hz

tickCoordinate :: TickRate -> Rational -> Rational
tickCoordinate (TickRate hz) seconds = fromIntegral hz * seconds

-- | First transition ending at or after an event. Zero belongs to tick one.
nominalTick :: TickRate -> Rational -> Either ReplayError Tick
nominalTick rate seconds = do
  checkTime seconds
  pure (max 1 (ceiling (tickCoordinate rate seconds)))

-- | The transition ending at a numbered tick, with inputs in application order.
-- Integrate with a single fixed duration, given by @tickTime rate 1@.
type Step a s = Tick -> [a] -> s -> s

-- | Preserve occurrence time and the tick that actually consumed the input.
data Applied a = Applied
  { eventTime :: !Rational
  , appliedTick :: !Tick
  , eventValue :: a
  } deriving (Eq, Show)

data Tape a = Tape !TickRate !(Seq (Applied a))
  deriving (Eq, Show)

-- | A timeline without inputs, for simulating an unassisted world.
emptyTape :: TickRate -> Tape a
emptyTape rate = Tape rate Seq.empty

-- | Build a script. Equal times preserve the order in which they were supplied.
tapeFromEvents :: TickRate -> [(Rational, a)] -> Either ReplayError (Tape a)
tapeFromEvents rate events = do
  scheduled <- traverse assign (sortOn fst events)
  pure (Tape rate (Seq.fromList scheduled))
  where
    assign (seconds, value) = do
      tick <- nominalTick rate seconds
      pure (Applied seconds tick value)

-- | Import a recording, including late inputs. Entries within one tick keep
-- their supplied application order, including across a serialization round trip.
tapeFromApplied :: TickRate -> [Applied a] -> Either ReplayError (Tape a)
tapeFromApplied rate events = do
  traverse_ (validateApplied rate) events
  pure (Tape rate (Seq.fromList (sortOn appliedTick events)))

validateApplied :: TickRate -> Applied a -> Either ReplayError ()
validateApplied rate event = do
  earliest <- nominalTick rate (eventTime event)
  let actual = appliedTick event
  if actual < earliest
    then Left (TickBeforeEvent earliest actual)
    else Right ()

-- | Insert edits into a validated recording. Equal ticks keep the old
-- entries first, followed by new entries in the order supplied. In
-- particular, recording one more axis value need not traverse the past.
insertApplied :: [Applied a] -> Tape a -> Either ReplayError (Tape a)
insertApplied edits (Tape rate events)
  | Seq.null events = tapeFromApplied rate edits
  | otherwise = do
      traverse_ (validateApplied rate) edits
      pure (Tape rate (Foldable.foldl' put events edits))
  where
    put prior e = Seq.insertAt (firstAfter (appliedTick e) prior) e prior

-- Binary search over the ordered sequence. The common append path probes
-- only the last entry. The exclusive upper bound can equal the length.
firstAfter :: Tick -> Seq (Applied a) -> Int
firstAfter tick xs
  | size == 0 || appliedTick (Seq.index xs (size-1)) <= tick = size
  | otherwise = search 0 (size-1)
  where
    size = Seq.length xs
    search lo hi
      | lo >= hi = lo
      | appliedTick (Seq.index xs mid) <= tick = search (mid+1) hi
      | otherwise = search lo mid
      where mid = lo + (hi-lo) `div` 2

tapeRate :: Tape a -> TickRate
tapeRate (Tape rate _) = rate

tapeEvents :: Tape a -> [Applied a]
tapeEvents (Tape _ events) = toList events

data Stepped a s = Stepped
  { steppedTick :: !Tick
  , previousState :: !s
  , currentState :: !s
  , pendingInputs :: !(Seq (Applied a))
  }

-- | A live world and its recording. Retain this value through scene changes.
data Live a s = Live !TickRate !Rational !(Seq (Applied a)) !(Stepped a s)

startLive :: TickRate -> s -> Live a s
startLive rate initial = Live rate 0 Seq.empty (Stepped 0 initial initial Seq.empty)

-- | Admit all inputs before closing ticks through the given clock reading.
-- A late input goes to the first open tick. Within an open tick, occurrence
-- time comes first and equal times preserve arrival order.
advanceLive :: Step a s -> Rational -> [(Rational, a)] -> Live a s -> Either ReplayError (Live a s)
advanceLive step now batch (Live rate lastClock recorded world) = do
  checkForward lastClock now
  admitted <- traverse admit (sortOn fst batch)
  let queued = mergeInputs (pendingInputs world) (Seq.fromList admitted)
      completed = floor (tickCoordinate rate now)
      advanced = runThrough step completed (world {pendingInputs = queued})
      consumedCount = Seq.length queued - Seq.length (pendingInputs advanced)
      consumed = Seq.take consumedCount queued
  pure (Live rate now (recorded >< consumed) advanced)
  where
    firstOpen = steppedTick world + 1
    admit (seconds, value)
      | seconds > now = Left (EventAheadOfClock now seconds)
      | otherwise = do
          tick <- nominalTick rate seconds
          pure (Applied seconds (max firstOpen tick) value)

mergeInputs :: Seq (Applied a) -> Seq (Applied a) -> Seq (Applied a)
mergeInputs = merge Seq.empty
  where
    merge !merged pending admitted = case (Seq.viewl pending, Seq.viewl admitted) of
      (EmptyL, _) -> merged >< admitted
      (_, EmptyL) -> merged >< pending
      (old :< remainingOld, new :< remainingNew)
        | inputOrder old <= inputOrder new -> merge (merged |> old) remainingOld admitted
        | otherwise -> merge (merged |> new) pending remainingNew
    inputOrder event = (appliedTick event, eventTime event)

liveTick :: Live a s -> Tick
liveTick (Live _ _ _ world) = steppedTick world

-- | At startup both ends are state zero. After that, this displays a
-- pose one tick behind the wall clock using only completed simulation states.
liveBracket :: Live a s -> Bracket s
liveBracket (Live rate now _ world)
  | steppedTick world == 0 = exactBracket world
  | otherwise = betweenBracket fraction world
  where
    fraction = tickCoordinate rate now - fromIntegral (steppedTick world)

-- | The inputs consumed through 'liveTick'. An input waiting on an open
-- tick becomes part of the recording when that tick completes.
liveTape :: Live a s -> Tape a
liveTape (Live rate _ recorded _) = Tape rate recorded

data Playback a s = Playback !TickRate !Rational !(Stepped a s)

startPlayback :: Tape a -> s -> Playback a s
startPlayback (Tape rate events) initial = Playback rate 0 (Stepped 0 initial initial events)

-- | Keep the simulated states, replacing only the inputs after the last
-- evaluated tick. A fractional sample has already evaluated its upper
-- neighbour. To apply edits to either side of that bracket, start a new
-- playback. Different tick rates cannot be spliced.
replaceFuture :: Tape a -> Playback a s -> Maybe (Playback a s)
replaceFuture (Tape rate events) (Playback old time world)
  | rate /= old = Nothing
  | otherwise =
      let pending = Seq.drop (firstAfter (steppedTick world) events) events
      in Just (Playback rate time world {pendingInputs = pending})

-- | Sample in nondecreasing time order. Each required tick is evaluated once.
-- Fractional times may evaluate the next tick to bracket the requested time.
advancePlayback :: Step a s -> Rational -> Playback a s -> Either ReplayError (Bracket s, Playback a s)
advancePlayback step now (Playback rate lastSample world) = do
  checkForward lastSample now
  let coordinate = tickCoordinate rate now
      (whole, fraction) = properFraction coordinate
      target = if fraction == 0 then whole else whole + 1
      advanced = runThrough step target world
      sampled = if fraction == 0 then exactBracket advanced else betweenBracket fraction advanced
  pure (sampled, Playback rate now advanced)

-- | Sample any nonnegative time from the initial state. For many sorted
-- samples, retain the cursor from 'advancePlayback' to share the work.
seek :: Step a s -> Tape a -> s -> Rational -> Either ReplayError (Bracket s)
seek step tape initial seconds = fst <$> advancePlayback step seconds (startPlayback tape initial)

-- | The two completed states around a sample and its exact fraction.
-- An exact tick collapses to one state with a fraction of zero.
data Bracket s = Bracket !Tick !s !Tick !s !Rational
  deriving (Eq, Show)

beforeTick :: Bracket s -> Tick
beforeTick (Bracket number _ _ _ _) = number

beforeState :: Bracket s -> s
beforeState (Bracket _ state _ _ _) = state

afterTick :: Bracket s -> Tick
afterTick (Bracket _ _ number _ _) = number

afterState :: Bracket s -> s
afterState (Bracket _ _ _ state _) = state

bracketAlpha :: Bracket s -> Rational
bracketAlpha (Bracket _ _ _ _ alpha) = alpha

-- | Project a bracket into any renderable pose using game-defined blending.
interpolate :: (Rational -> s -> s -> b) -> Bracket s -> b
interpolate blend (Bracket _ previous _ current alpha) = blend alpha previous current

exactBracket :: Stepped a s -> Bracket s
exactBracket world = Bracket tick current tick current 0
  where
    tick = steppedTick world
    current = currentState world

betweenBracket :: Rational -> Stepped a s -> Bracket s
betweenBracket alpha world =
  Bracket (tick - 1) (previousState world) tick (currentState world) alpha
  where
    tick = steppedTick world

runThrough :: Step a s -> Tick -> Stepped a s -> Stepped a s
runThrough step target = run
  where
    run world@(Stepped tick _ current pending)
      | tick >= target = world
      | otherwise =
          let nextTick = tick + 1
              (ready, waiting) = Seq.spanl ((== nextTick) . appliedTick) pending
              nextState = step nextTick (map eventValue (toList ready)) current
          in run (Stepped nextTick current nextState waiting)

checkTime :: Rational -> Either ReplayError ()
checkTime seconds
  | seconds < 0 = Left (NegativeTime seconds)
  | otherwise = Right ()

checkForward :: Rational -> Rational -> Either ReplayError ()
checkForward previous now = do
  checkTime now
  if now < previous
    then Left (ClockReversed previous now)
    else Right ()

-- | Convert a reading of the same monotonic nanosecond clock as the origin.
hostTimeSince :: Word64 -> Word64 -> Either ReplayError Rational
hostTimeSince origin stamp
  | stamp < origin = Left (BeforeHostOrigin origin stamp)
  | otherwise = Right (toInteger (stamp - origin) % 1000000000)

-- | Carry the original window event, including its host sequence number.
windowEventSince :: Word64 -> TimedWindowEvent -> Either ReplayError (Rational, TimedWindowEvent)
windowEventSince origin event = do
  seconds <- hostTimeSince origin (windowEventTimeNSec event)
  pure (seconds, event)

newtype SampleRate = SampleRate Integer deriving (Eq, Show)

mkSampleRate :: Integer -> Either ReplayError SampleRate
mkSampleRate hz
  | hz <= 0 = Left (InvalidSampleRate hz)
  | otherwise = Right (SampleRate hz)

-- | The frame whose sample starts at or immediately before a session time.
sampleAtOrBefore :: SampleRate -> Rational -> Either ReplayError Word64
sampleAtOrBefore rate seconds = sampleAt floor rate seconds

-- | The first frame at or after a session time. Use this for scheduling cues.
sampleAtOrAfter :: SampleRate -> Rational -> Either ReplayError Word64
sampleAtOrAfter rate seconds = sampleAt ceiling rate seconds

sampleAtTick :: SampleRate -> TickRate -> Tick -> Either ReplayError Word64
sampleAtTick audio simulation = sampleAtOrAfter audio . tickTime simulation

secondsAtSample :: SampleRate -> Word64 -> Rational
secondsAtSample (SampleRate hz) frame = toInteger frame % hz

sampleAt :: (Rational -> Integer) -> SampleRate -> Rational -> Either ReplayError Word64
sampleAt roundSample (SampleRate hz) seconds = do
  checkTime seconds
  let frame = roundSample (seconds * fromInteger hz)
  if frame > toInteger (maxBound :: Word64)
    then Left (SampleIndexOverflow frame)
    else Right (fromInteger frame)
