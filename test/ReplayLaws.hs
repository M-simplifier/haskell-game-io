module Main (main) where

import Control.Monad (forM_, unless)
import Data.Foldable qualified as Foldable
import Data.List (partition)
import Data.Ratio ((%))
import Data.Word (Word64)
import GameIO.Input qualified as Input
import GameIO.Replay
import System.Exit (die)

main :: IO ()
main = do
  rate <- success (mkTickRate 120)
  tickBoundaries rate
  orderedWindowEdges rate
  queuedWindowInput rate
  liveRecording rate
  editRecording rate
  sampling rate
  turningFlight rate
  partitionLaw
  audioBoundaries rate
  putStrLn "Replay laws passed"

editRecording :: TickRate -> IO ()
editRecording rate = do
  let a = tickTime rate 1
      b = tickTime rate 2
      c = tickTime rate 3
      original = [Applied a 1 'a', Applied a 2 'b', Applied b 2 'c', Applied 0 4 'd']
      edits = [Applied c 3 'e',Applied 0 2 'f',Applied a 1 'g',Applied b 2 'h',Applied 0 7 'i']
      step _ inputs history = history ++ inputs
  base <- success (tapeFromApplied rate original)
  changed <- success (insertApplied edits base)
  check "equal-tick edits follow existing input even with earlier timestamps"
    (map eventValue (tapeEvents changed) == "agbcfhedi")
  let entries = [Applied 0 (1 + (n*37) `mod` 19) n | n <- [1..200]]
  expected <- success (tapeFromApplied rate entries)
  forM_ [0..length entries] $ \i -> do
    let (left,right) = splitAt i entries
    prefix <- success (tapeFromApplied rate left)
    check "incremental insertion agrees with a full import" (insertApplied right prefix == Right expected)
  expectError "no partial insert on invalid timestamp" (TickBeforeEvent 3 2)
    (insertApplied (edits ++ [Applied c 2 'x']) base)
  (_,cursor) <- success (advancePlayback step (a/2) (startPlayback base ""))
  updated <- maybe (die "matching rates") pure (replaceFuture changed cursor)
  (bracket,_) <- success (advancePlayback step (tickTime rate 7) updated)
  check "an interpolated tick is closed, later inputs change" (afterState bracket == "abcfhedi")
  check "the original cursor still owns its pending events"
    (fmap (afterState . fst) (advancePlayback step (tickTime rate 7) cursor) == Right "abcd")
  other <- success (mkTickRate 30)
  check "cannot splice incompatible rates"
    (case replaceFuture (emptyTape other) cursor of Nothing -> True; Just _ -> False)

check :: String -> Bool -> IO ()
check label holds = unless holds (die ("Failed: " ++ label))

success :: Show e => Either e a -> IO a
success = either (die . show) pure

expectError :: (Show e, Eq e) => String -> e -> Either e a -> IO ()
expectError label expected result = case result of
  Left actual -> check (label ++ ": " ++ show actual) (actual == expected)
  Right _ -> die ("Unexpected success: " ++ label)

tickBoundaries :: TickRate -> IO ()
tickBoundaries rate = do
  let tick1 = tickTime rate 1
      epsilon = 1 % 1000000000000000000
      windows = [(0, 1), (tick1 - epsilon, 1), (tick1, 1), (tick1 + epsilon, 2)]
  check "tick rate reports hertz" (ticksPerSecond rate == 120)
  forM_ windows $ \(time, tick) ->
    check ("tick boundary " ++ show time) (nominalTick rate time == Right tick)
  check "tick coordinates retain long-horizon precision"
    (nominalTick rate (tickTime rate (2 ^ (80 :: Int) + 1)) == Right (2 ^ (80 :: Int) + 1))
  expectError "zero rate" (InvalidTickRate 0) (mkTickRate 0)
  expectError "negative event" (NegativeTime (-epsilon)) (tapeFromEvents rate [(-epsilon, ())])
  expectError "recording cannot claim early consumption" (TickBeforeEvent 2 1)
    (tapeFromApplied rate [Applied (tick1 + epsilon) 1 ()])
  expectError "initial state never consumes input" (TickBeforeEvent 1 0)
    (tapeFromApplied rate [Applied 0 0 ()])

orderedWindowEdges :: TickRate -> IO ()
orderedWindowEdges rate = do
  let start = (maxBound :: Word64) - 20000000
      stamped = start + 8333333
      down = Input.KeyMessage 87 17 False True False
      up = down {Input.keyDown = False}
      messages =
        [ Input.TimedWindowEvent stamped 4 (Input.WindowFocusChanged True)
        , Input.TimedWindowEvent stamped 5 (Input.WindowKeyChanged down)
        , Input.TimedWindowEvent stamped 6 (Input.WindowKeyChanged up)
        ]
      reduceTick _ inputs (input, changes) =
        let (next, edges) = Input.reduceInput input inputs
        in (next, changes ++ edges)
  check "host stamps just below and above a 120 Hz boundary"
    ((hostTimeSince start stamped >>= nominalTick rate) == Right 1
    && (hostTimeSince start (stamped + 1) >>= nominalTick rate) == Right 2)
  expectError "window time preceding origin" (BeforeHostOrigin start (start - 1))
    (hostTimeSince start (start - 1))
  script <- success (traverse (windowEventSince start) messages >>= tapeFromEvents rate)
  point <- success (seek reduceTick script (Input.initialInput, []) (tickTime rate 1))
  let (input, edges) = afterState point
  check "down and up in one tick are ordered edges with no held key"
    (edges ==
      [ (Input.HostStamp stamped 4, Input.InputFocus True)
      , (Input.HostStamp stamped 5, Input.InputKey Input.KeyPressed down)
      , (Input.HostStamp stamped 6, Input.InputKey Input.KeyReleased up)
      ] && not (Input.keyHeld input down))

queuedWindowInput :: TickRate -> IO ()
queuedWindowInput rate = do
  let origin = 1000000000
      receipt = Input.TimedWindowEvent (origin + 20000000) 13 (Input.WindowPointerDelta 2 3)
      estimate = Input.estimateQueueTiming 95 110 (Input.windowEventTimeNSec receipt)
      observed = Input.observeWindowEvent 0 receipt (Just estimate)
      replayed = Input.replayWindowEvent observed
      step _ inputs previous = previous ++ map Input.eventStamp inputs
  stamped <- success (windowEventSince origin replayed)
  check "window observation retains both receipt and ordered queue estimate"
    (Input.observedWindowEvent observed == receipt
    && Input.observedQueueTiming observed == Just estimate
    && fst stamped == 1 % 200
    && Input.windowEventSequence replayed == Input.windowEventSequence receipt)
  closed <- success (advanceLive step (tickTime rate 1) [] (startLive rate []))
  arrived <- success (advanceLive step (1 % 50) [stamped] closed)
  check "a queue timestamp and a late applied tick survive together"
    (nominalTick rate (fst stamped) == Right 1
    && tapeEvents (liveTape arrived) == [Applied (1 % 200) 2 replayed]
    && afterState (liveBracket arrived) == [Input.HostStamp (origin + 5000000) 13])

liveRecording :: TickRate -> IO ()
liveRecording rate = do
  let tick1 = tickTime rate 1
      tick2 = tickTime rate 2
      early = tick1 / 2
      step tick events state = state ++ [(tick, events)]
      begin = startLive rate []
  holding <- success (advanceLive step early [(early, 'b')] begin)
  check "a fractional frame can admit input without completing a tick"
    (liveTick holding == 0 && null (tapeEvents (liveTape holding)))
  reordered <- success (advanceLive step early [(0, 'a'), (early, 'c')] holding)
  closed <- success (advanceLive step tick1 [] reordered)
  oneBatch <- success (advanceLive step tick1 [(early,'b'), (0,'a'), (early,'c')] begin)
  check "open tick preserves temporal and tie order across batches"
    (tapeEvents (liveTape closed) == tapeEvents (liveTape oneBatch)
    && afterState (liveBracket closed) == [(1, "abc")])
  queued <- success (advanceLive step tick1 [(0,'d'), (tick1,'e')] closed)
  check "late arrival at the same clock cannot reopen a completed tick"
    (liveTick queued == 1 && liveTape queued == liveTape closed)
  finished <- success (advanceLive step tick2 [] queued)
  let evidence = tapeEvents (liveTape finished)
  check "recording retains original time and actual applied tick"
    (evidence == [Applied 0 1 'a', Applied early 1 'b', Applied early 1 'c',
                  Applied 0 2 'd', Applied tick1 2 'e'])
  restored <- success (tapeFromApplied rate evidence)
  fromTape <- success (seek step restored [] tick2)
  check "recorded tape reproduces late input exactly"
    (afterState fromTape == afterState (liveBracket finished)
    && afterState fromTape == [(1, "abc"), (2, "de")])
  authored <- success (tapeFromApplied rate [Applied tick1 2 'x', Applied 0 2 'y'])
  check "explicit application order survives import"
    (map eventValue (tapeEvents authored) == "xy")
  expectError "live clock rewind" (ClockReversed tick2 tick1)
    (advanceLive step tick1 [] finished)
  expectError "future input in a live batch" (EventAheadOfClock tick1 tick2)
    (advanceLive step tick1 [(0,'a'), (tick2,'b')] begin)
  retried <- success (advanceLive step tick1 [(0,'a')] begin)
  check "retry from the original cursor admits each input once"
    (afterState (liveBracket retried) == [(1, "a")])

sampling :: TickRate -> IO ()
sampling rate = do
  let step tick _ state = state + 2 * toInteger tick - 1
      blend alpha a b = fromInteger a + alpha * fromInteger (b - a)
      atHalf = tickTime rate 1 / 2
      atOne = tickTime rate 1
      atOneAndHalf = atOne + atHalf
      zero = 0 :: Integer
      begin = startLive rate zero
  tape <- success (tapeFromEvents rate ([] :: [(Rational, ())]))
  initial <- success (seek step tape zero 0)
  check "time zero samples the initial state without stepping"
    (beforeTick initial == 0 && afterTick initial == 0 && afterState initial == zero)
  (half, playedHalf) <- success (advancePlayback step atHalf (startPlayback tape zero))
  check "offline fractional sample brackets true times"
    (beforeTick half == 0 && afterTick half == 1 && bracketAlpha half == 1 % 2
    && interpolate blend half == 1 % 2)
  (repeatHalf, sameTick) <- success (advancePlayback step atHalf playedHalf)
  check "resampling a time reuses the current simulation states" (repeatHalf == half)
  expectError "playback cannot reverse within its bracket" (ClockReversed atHalf (atHalf / 2))
    (advancePlayback step (atHalf / 2) playedHalf)
  (exact, playedOne) <- success (advancePlayback step atOne sameTick)
  check "exact time collapses to that tick's state"
    (beforeTick exact == 1 && afterTick exact == 1 && interpolate blend exact == 1)
  (fractional, _) <- success (advancePlayback step atOneAndHalf playedOne)
  check "consecutive brackets share an endpoint"
    (beforeState fractional == afterState exact && interpolate blend fractional == 5 % 2)
  fromStart <- success (seek step tape zero atOneAndHalf)
  check "seek and sequential playback agree" (fractional == fromStart)
  live <- success (advanceLive step atOneAndHalf [] begin)
  check "live display lags exactly one tick once there are two completed states"
    (interpolate blend (liveBracket live) == interpolate blend half)
  expectError "negative seek" (NegativeTime (-1)) (seek step tape zero (-1))

data Region = Coast | Basin deriving (Eq, Show)
data PilotInput = Steer !Int | Cross deriving (Eq, Show)

data Craft = Craft
  { direction :: !Int
  , headingUnits :: !Int
  , east :: !Double
  , north :: !Double
  , region :: !Region
  , regionEntry :: !Tick
  } deriving (Eq, Show)

fly :: TickRate -> Step PilotInput Craft
fly rate tick inputs previous =
  let steered = Foldable.foldl' control previous inputs
      heading = headingUnits steered + direction steered
      dt = fromRational (tickTime rate 1)
      yaw = fromIntegral heading * dt
  in steered {headingUnits = heading, east = east steered + cos yaw * dt, north = north steered + sin yaw * dt}
  where
    control craft input = case input of
      Steer amount -> craft {direction = amount}
      Cross -> craft {region = Basin, regionEntry = tick}

turningFlight :: TickRate -> IO ()
turningFlight rate = do
  let initial = Craft 0 0 0 0 Coast 0
      controls = [(0, Steer 1), (251 % 1000, Steer (-1)), (61 % 120, Cross),
                  (61 % 120, Steer 1), (751 % 1000, Steer 0)]
      step = fly rate
      sharedTimes = [frame % 30 | frame <- [0..30]]
      times fps = [frame % fps | frame <- [0..fps]]
      select fps values = [pose | (time, pose) <- zip (times fps) values, time `elem` sharedTimes]
      referenceHeading tick = min tick 30 - max 0 (min tick 60 - 30) + max 0 (min tick 90 - 60)
      headings = map ((/ 120) . fromIntegral . referenceHeading) ([1..120] :: [Int])
      expectedEast = sum (map cos headings) / 120
      expectedNorth = sum (map sin headings) / 120
  tape <- success (tapeFromEvents rate controls)
  at30 <- simulate step (startPlayback tape initial) (times 30)
  forM_ [60,120] $ \fps -> do
    frames <- simulate step (startPlayback tape initial) (times fps)
    check ("matching flight poses at 30 and " ++ show fps ++ " fps") (select fps frames == at30)
  forM_ [30,60,120] $ \fps -> do
    (live, _) <- foldLive step (startLive rate initial) controls (times fps)
    check ("same capture at " ++ show fps ++ " fps") (liveTape live == tape)
  finish <- success (seek step tape initial 1)
  let craft = afterState finish
  check "flight matches independently integrated headings and coordinates"
    (headingUnits craft == 30 && abs (east craft - expectedEast) < 1e-12
    && abs (north craft - expectedNorth) < 1e-12)
  before <- success (seek step tape initial (60 % 120))
  after <- success (seek step tape initial (61 % 120))
  check "crossing preserves world time and accumulated travel"
    (region (afterState before) == Coast && region (afterState after) == Basin
    && regionEntry craft == 61 && afterTick finish == 120
    && east (afterState after) > east (afterState before))

simulate :: Step a s -> Playback a s -> [Rational] -> IO [s]
simulate _ _ [] = pure []
simulate step playback (time : times) = do
  (point, next) <- success (advancePlayback step time playback)
  rest <- simulate step next times
  pure (afterState point : rest)

foldLive :: Step a s -> Live a s -> [(Rational, a)] -> [Rational] -> IO (Live a s, [(Rational, a)])
foldLive _ cursor waiting [] = pure (cursor, waiting)
foldLive step cursor waiting (time : times) = do
  let (batch, later) = partition ((<= time) . fst) waiting
  advanced <- success (advanceLive step time batch cursor)
  foldLive step advanced later times

partitionLaw :: IO ()
partitionLaw = forM_ [7, 60, 120] $ \hz -> do
  rate <- success (mkTickRate hz)
  forM_ [11, 37, 64, 127] $ \denominator -> do
    let events = [(i % denominator, i) | i <- [0..denominator]]
        finish = 1 + tickTime rate 2
        step tick inputs old = Foldable.foldl' (\code event -> code * 167 + event) (old + toInteger tick) inputs
        initial = 1
    tape <- success (tapeFromEvents rate events)
    atEnd <- success (seek step tape initial finish)
    let expectedTicks =
          [ (time, tick)
          | (time, _) <- events
          , tick <- [1..fromInteger hz]
          , tickTime rate tick >= time
          , tick == 1 || tickTime rate (tick - 1) < time
          ]
    check "quantization matches the interval definition"
      (map (\event -> (eventTime event, appliedTick event)) (tapeEvents tape) == expectedTicks)
    forM_ [13, 30, 60, 144] $ \fps -> do
      let schedule = [frame % fps | frame <- [0..fps]] ++ [finish]
      (live, waiting) <- foldLive step (startLive rate initial) events schedule
      check "partitioning a timed stream preserves application and state"
        (null waiting && liveTape live == tape && afterState (liveBracket live) == afterState atEnd)

audioBoundaries :: TickRate -> IO ()
audioBoundaries rate = do
  audio <- success (mkSampleRate 44100)
  expectError "invalid sample rate" (InvalidSampleRate (-1)) (mkSampleRate (-1))
  check "first and second tick at 44.1 kHz use exact rounding"
    (sampleAtOrBefore audio (tickTime rate 1) == Right 367
    && sampleAtTick audio rate 1 == Right 368
    && sampleAtTick audio rate 2 == Right 735)
  forM_ [0, 1 % 1000, 1 % 44100, 1 % 120, 29 % 40, 42] $ \time -> do
    below <- success (sampleAtOrBefore audio time)
    above <- success (sampleAtOrAfter audio time)
    check "adjacent audio frames bracket time"
      (secondsAtSample audio below <= time && time <= secondsAtSample audio above && above - below <= 1)
  let lastFrame = maxBound :: Word64
      pastLast = secondsAtSample audio lastFrame + 1 % 88200
  check "maximal sample index round trips without wrapping"
    (sampleAtOrAfter audio (secondsAtSample audio lastFrame) == Right lastFrame
    && sampleAtOrBefore audio pastLast == Right lastFrame)
  expectError "overflow is reported before conversion" (SampleIndexOverflow (toInteger lastFrame + 1))
    (sampleAtOrAfter audio pastLast)
