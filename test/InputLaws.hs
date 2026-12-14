module Main (main) where

import Control.Monad (forM_, unless)
import Data.List qualified as List
import Data.Ratio ((%))
import Data.Word (Word64)
import GameIO.Input
import GameIO.Replay qualified as Replay

main :: IO ()
main = do
  clockProjection
  replayPlacement
  focusRecovery
  pointerIntervals
  pointerBurst
  gamepadIntervals
  calibration
  putStrLn "Input clocks, fixed-tick placement, focus recovery, gamepads and pointer intervals passed."

gamepadIntervals :: IO ()
gamepadIntervals = do
  let held = padSample [PadA,PadLB] (16000,0) (0,0) 0 0
      sample slot = WindowGamepad slot . Just
      connect slot = sample slot neutralSample
      moving = sample Pad1 held
      focus = WindowFocusChanged True
      lose = WindowFocusChanged False
      events = stamp
        [ moving, focus, moving, moving, connect Pad1, moving, moving
        , connect Pad2, sample Pad2 held, WindowGamepad Pad1 Nothing
        , moving, lose, connect Pad1, focus, moving, connect Pad1, moving, connect Pad1 ]
      (final, logbook) = reduceInput initialInput events
      first = [(serial,c) | (HostStamp _ serial,InputGamepad Pad1 c) <- logbook]
      visits = [(n,padConnected s,padReady s,buttonHeld PadA s)
               | (n,c) <- first, let s = padAfter c]
      (two, _) = reduceInput initialInput (take 10 events)
      (lost, _) = reduceInput initialInput (take 13 events)
  check "connect held, neutral, press, unplug, replug and refocus"
    (visits == [(2,True,False,False),(4,True,True,False),(5,True,True,True)
               ,(9,False,False,False),(10,True,False,False),(14,True,False,False)
               ,(15,True,True,False),(16,True,True,True),(17,True,True,False)])
  check "loss cancels controls without a false button release"
    ([i | (i,c) <- first, buttonPressed PadA c] == [5,16]
      && [i | (i,c) <- first, buttonReleased PadLB c] == [17]
      && gamepad two Pad1 == noPad && buttonHeld PadA (gamepad two Pad2)
      && all ((== noPad) . gamepad lost) [Pad1 .. Pad4])
  forM_ [0..length events] $ \n -> do
    let (a,b) = splitAt n events
        (state,earlier) = reduceInput initialInput a
        (end,later) = reduceInput state b
    check "splitting a batch preserves every change and every slot"
      (end == final && earlier ++ later == logbook)
  let timed = zipWith (\n e -> e {windowEventTimeNSec = milliseconds n}) [0..] events
      step _ inputs (s,seen) =
        let (next,changes) = reduceInput s inputs in (next,seen ++ changes)
  rate <- success (Replay.mkTickRate 100)
  batch <- success (traverse (Replay.windowEventSince 0) timed)
  live <- success (Replay.advanceLive step (2%100) batch (Replay.startLive rate (initialInput,[])))
  replayed <- success (Replay.seek step (Replay.liveTape live) (initialInput,[]) (2%100))
  check "same-tick pad edges survive recording and playback"
    (Replay.afterState replayed == reduceInput initialInput timed
      && Replay.afterState replayed == Replay.afterState (Replay.liveBracket live))

calibration :: IO ()
calibration = do
  let threshold = padSample [] (7849,0) (0,-8689) 30 30
      (ready,_) = stepPad noPad (Just threshold)
      readPad = fst . stepPad ready . Just
      justOutside = padSample [] (7850,0) (0,-8690) 31 255
      beyond = readPad justOutside
      full = readPad (padSample [] (-32768,32767) (0,-32768) 255 0)
      (x,y) = leftStick full
      near a b = abs (a-b) < (0.000001 :: Float)
  check "inclusive radial and trigger boundaries"
    (padReady ready && leftStick ready == (0,0) && rightStick ready == (0,0)
      && leftTrigger ready == 0 && rightTrigger ready == 0
      && fst (leftStick beyond) > 0 && snd (rightStick beyond) < 0
      && near (leftTrigger beyond) (1/225) && rightTrigger beyond == 1)
  check "full diagonal keeps heading and unit length without signed overflow"
    (near (x*x + y*y) 1 && x < 0 && y > 0 && rightStick full == (0,-1))
  check "invalid calibration never divides by zero"
    (all (== Nothing) [deadZones 32767 0 0,deadZones 0 65535 0,deadZones 0 0 255])
  tuned <- maybe (fail "custom dead zones") pure (deadZones 8000 9000 32)
  let (custom,_) = reduceInputWithDeadZones tuned initialInput
        (stamp [WindowFocusChanged True,WindowGamepad Pad4 (Just justOutside)])
  check "custom zones govern arming as well as movement"
    (not (padReady (gamepad custom Pad4))
      && padReady (fst (stepPadWith tuned noPad (Just justOutside {sampleRightTrigger = 0}))))
  forM_ [Pad1 .. Pad4] $ \slot ->
    forM_ [minBound..maxBound] $ \button -> do
      let samples = stamp [WindowFocusChanged True, WindowGamepad slot (Just neutralSample)
                          ,WindowGamepad slot (Just (padSample [button] (0,0) (0,0) 0 0))]
          (s,cs) = reduceInput initialInput samples
      check "one press, one slot, one button"
        ([(p,b) | p <- [Pad1 .. Pad4], b <- [minBound..maxBound], buttonHeld b (gamepad s p)]
           == [(slot,button)] && length cs == 3)

clockProjection :: IO ()
clockProjection = do
  let old = estimateQueueTiming 0xfffffff9 0x100000005 1000000000
      uncertain = estimateQueueTiming 12 11 1000000000
      preEpoch = estimateQueueTiming 1 2 1
  check "DWORD rollover retains both the posted clock and the projected delay"
    (queueTimeMSec old == 0xfffffff9 && queueEstimatedNSec old == Just 988000000)
  check "long-running Windows sessions keep their full uptime"
    (unwrapQueueTimeMSec 0x80000019 0x280000020 == Just 0x280000019)
  check "ambiguous projection leaves the original timestamp available"
    (queueTimeMSec uncertain == 12 && queueEstimatedNSec uncertain == Nothing)
  check "an invalid epoch cannot underflow the monotonic clock" (queueEstimatedNSec preEpoch == Nothing)
  check "a future or pre-boot time cannot unwrap as an old message"
    (unwrapQueueTimeMSec 0x80000000 0 == Nothing && unwrapQueueTimeMSec 0xffffffff 0 == Nothing)

replayPlacement :: IO ()
replayPlacement = do
  rate <- success (Replay.mkTickRate 100)
  let origin = 1000000000
      received = origin + milliseconds 50
      opening = TimedWindowEvent origin 0 (WindowFocusChanged True)
      down = TimedWindowEvent received 1 (WindowKeyChanged letter)
      up = TimedWindowEvent received 2 (WindowKeyChanged (letter {keyDown = False}))
      pressed = observeWindowEvent origin down (Just (estimateQueueTiming 1005 1050 received))
      released = observeWindowEvent (windowEventTimeNSec (replayWindowEvent pressed)) up
        (Just (estimateQueueTiming 1007 1050 received))
      resize = TimedWindowEvent received 3 (WindowResized 179 113)
      sync = observeWindowEvent origin resize Nothing
      afterResize = observeWindowEvent received (up {windowEventSequence = 4}) (observedQueueTiming released)
      state = Replay.startLive rate (initialInput, [])
      step _ events (input, seen) =
        let (next, changes) = reduceInput input events
        in (next, seen ++ map snd changes)
  check "the received input and sequence are available unchanged"
    (observedWindowEvent pressed == down && windowEventSequence (replayWindowEvent released) == 2)
  check "a queued estimate cannot reorder an earlier synchronous change"
    (windowEventTimeNSec (replayWindowEvent sync) == received
      && windowEventTimeNSec (replayWindowEvent afterResize) == received)
  focus <- success (Replay.windowEventSince origin opening)
  movement <- success (traverse (Replay.windowEventSince origin . replayWindowEvent) [pressed, released])
  caughtUp <- success (Replay.advanceLive step (6 % 100) (focus : movement) state)
  beforeReceipt <- success (Replay.advanceLive step (4 % 100) [focus] state)
  late <- success (Replay.advanceLive step (6 % 100) movement beforeReceipt)
  let fromTape = Replay.tapeEvents . Replay.liveTape
      observations = Replay.afterState . Replay.liveBracket
      keyTick app = map Replay.appliedTick (drop 1 (fromTape app))
  check "a stalled poll can recover both key edges for their open tick" (keyTick caughtUp == [1, 1])
  check "a closed tick still admits both operations at the first open tick"
    (keyTick late == [5, 5] && map Replay.eventTime (drop 1 (fromTape late)) == [5 % 1000, 7 % 1000])
  check "both edges are ordered even when the final key state is up"
    (observations caughtUp == observations late
      && snd (observations late) == [InputFocus True, InputKey KeyPressed letter,
        InputKey KeyReleased (letter {keyDown = False})]
      && not (keyHeld (fst (observations late)) letter))

focusRecovery :: IO ()
focusRecovery = do
  let repeated = letter {keyRepeated = True}
      released = letter {keyDown = False}
      events = stamp
        [ WindowFocusChanged True
        , WindowKeyChanged letter
        , WindowPointerButton PointerRight True 3 5
        , WindowTextCodeUnit 0xd83d
        , WindowFocusChanged False
        , WindowKeyChanged repeated
        , WindowPointerDelta 23 29
        , WindowFocusChanged True
        , WindowKeyChanged repeated
        , WindowKeyChanged released
        , WindowTextCodeUnit 0xde42
        , WindowKeyChanged letter
        , WindowKeyChanged released
        ]
      (end, changes) = reduceInput initialInput events
  check "focus loss releases gameplay controls and resets unfinished text"
    (map snd changes ==
      [ InputFocus True, InputKey KeyPressed letter, InputButton PointerRight True 3 5
      , InputFocus False, InputCancel FocusLost, InputFocus True, InputText '\xfffd'
      , InputKey KeyPressed letter, InputKey KeyReleased released
      ]
      && hasFocus end
      && not (pointerHeld end PointerRight || virtualKeyHeld end (keyVirtual letter)))

pointerIntervals :: IO ()
pointerIntervals = do
  let (focused, _) = reduceInput initialInput (stamp [WindowFocusChanged True])
      sequenceEvents = stamp
        [ WindowPointerButton PointerRight True 1 5
        , WindowPointerDelta 400 25
        , WindowPointerCaptureLost
        , WindowKeyChanged letter
        , WindowPointerWheel 0 120 3 7
        ]
      next = TimedWindowEvent 5 5 (WindowPointerDelta 3 7)
  accepted <- success (acceptEvents sequenceEvents initialTimeline)
  let discarded = discardPointerMotion accepted
  check "discarding raw motion for an ended gesture is idempotent" (discardPointerMotion discarded == discarded)
  check "ending a gesture still remembers sequence order"
    (acceptEvents sequenceEvents discarded ==
      Left (ReorderedEvent (HostStamp 4 4) (HostStamp 0 0)))
  (ready, nextTimeline) <- success (takeThrough 4 discarded)
  (resumed, _) <- success (acceptEvents [next] nextTimeline >>= takeThrough 5)
  let (afterPrevious, changes) = reduceInput focused ready
  check "ending capture retains buttons, cancellation, keyboard and wheel"
    (map snd changes == [InputButton PointerRight True 1 5, InputCancel PointerCaptureLost,
       InputKey KeyPressed letter, InputWheel 0 120 3 7]
      && not (pointerHeld afterPrevious PointerRight)
      && keyHeld afterPrevious letter
      && pointerPosition afterPrevious == Just (3, 7))
  check "motion from the next gesture is retained" (resumed == [next])

pointerBurst :: IO ()
pointerBurst = do
  let count = 100000 :: Int
      events = stamp (WindowFocusChanged True : replicate count (WindowPointerDelta 1 (-2)))
      accumulate total (_, InputDelta dx dy) = total + dx - dy
      accumulate total _ = total
      (finalState, observed) = reduceInput initialInput events
  check "large raw bursts keep every ordered delta online"
    (hasFocus finalState && length observed == count + 1 && List.foldl' accumulate 0 observed == 3 * count)

letter :: KeyMessage
letter = KeyMessage 0x41 0x1e False True False

milliseconds :: Word64 -> Word64
milliseconds = (* 1000000)

stamp :: [WindowEvent] -> [TimedWindowEvent]
stamp = zipWith (\sequenceNumber -> TimedWindowEvent sequenceNumber sequenceNumber) [0..]

check :: String -> Bool -> IO ()
check name condition = unless condition (fail name)

success :: Show e => Either e a -> IO a
success = either (fail . show) pure
