module Main (main) where

import Control.Monad (unless)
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
  putStrLn "Input clocks, fixed-tick placement, focus recovery and pointer intervals passed."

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
