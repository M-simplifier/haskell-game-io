# Window input and simulation ticks

For controllers, see [Gamepad input and the 0.4 event changes](gamepads.md).
Gamepad samples share this event stream and its receipt clock.

Suppose a player taps a key while the game spends 80 ms rendering. The next
Win32 pump may dispatch both edges in one pass. The game can recover their
order and use the message queue times to decide which simulation ticks should
see them. A recording can also show what happened if those ticks had already
closed.

When upgrading from 0.1, check code that compensated for wheel events.
`InputWheel dx dy x y` keeps the original field order. After reducing a wheel
event, `pointerPosition` now returns the client position `(x,y)`. The older
reducer stored the wheel deltas there.

## Read a batch before stepping the world

Call `pollWindowEventsObserved` on the thread that owns the window. Each result
contains the event and its dispatch sequence along with these clocks.

| Read | Meaning |
| --- | --- |
| `observedWindowEvent` | The original event with a high-resolution monotonic receipt stamp. `pollWindowEventsStamped` returns this same view. |
| `observedQueueTiming` | The Win32 message queue time when the pump had a matching `MSG`. `queueTimeMSec` holds the original 32-bit value. `queueEstimatedNSec` projects it onto the host monotonic clock when the clock sample permits it. |
| `replayWindowEvent` | The candidate occurrence time for simulation. This uses the queue estimate when available and the receipt stamp otherwise. It preserves dispatch order, even when a sent focus or resize callback precedes a message with an older queue time. |
| `appliedTick` from `GameIO.Replay` | The tick that actually used the event. A late event goes to the first open tick. |

Win32 posts messages with a millisecond timestamp. The projection uses
`GetTickCount64` and the Haskell monotonic clock, with typical system tick
resolution of 10–16 ms. It handles rollover and leaves ambiguous estimates
absent. Synchronous callbacks have a receipt stamp. Subtract the estimated
posting time from the receipt stamp to estimate queue delay. A character
message produced by translation has its own posting time. Windows can
coalesce ordinary mouse moves. Key repeat changes describe the Windows
messages that arrived. [MSG](https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-msg),
[GetMessageTime](https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-getmessagetime),
[GetTickCount64](https://learn.microsoft.com/en-us/windows/win32/api/sysinfoapi/nf-sysinfoapi-gettickcount64),
[TranslateMessage](https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-translatemessage),
[Mouse input](https://learn.microsoft.com/en-us/windows/win32/inputdev/about-mouse-input),
[WM_KEYDOWN](https://learn.microsoft.com/en-us/windows/win32/inputdev/wm-keydown).

This example puts pre-origin events at the start of the session. Capture
`origin` from `getMonotonicTimeNSec` before showing the interactive window to
include its initial focus event. Sample the frame's clock after pumping.

```haskell
import Data.Word (Word64)
import GameIO.Platform
import GameIO.Replay qualified as Replay
import GHC.Clock (getMonotonicTimeNSec)

readBatch
  :: Word64
  -> Window
  -> IO (Either Replay.ReplayError (Rational, [(Rational, TimedWindowEvent)]))
readBatch origin window = do
  observed <- pollWindowEventsObserved window
  now <- getMonotonicTimeNSec
  pure $ do
    seconds <- Replay.hostTimeSince origin now
    inputs <- traverse relative observed
    pure (seconds, inputs)
  where
    relative sample = Replay.windowEventSince origin $
      let event = replayWindowEvent sample
      in event {windowEventTimeNSec = max origin (windowEventTimeNSec event)}
```

Pass the clock and the batch to `Replay.advanceLive`. Your step can use
`reduceInput` to turn these events into key edges, text, motion, and held
state. A tap yields a press and a release even if one step consumes both.
Use `Replay.liveTape` to keep the occurrence times and the applied ticks.
The [Replay guide](replay.md) describes playback and sampling.

## Suspend and resume a gesture

Focus loss clears held keys, pointer buttons, and partial UTF-16 text in
`reduceInput`. While unfocused, the reducer handles window lifecycle events.
An auto-repeat after focus returns needs a new press before it can affect
held state. For newly focused windows, Win32 also filters queued key, button,
wheel, text and raw-motion messages known to predate the focus interval.

Use `setPointerCapture window True` for an absolute drag. Use
`setRelativePointerMode window True` for looking around while the cursor is
confined and hidden. Apply `WindowPointerDelta` while your relative gesture
is active. Check `windowRelativePointerMode` after requesting the mode.
Windows allows one Raw Input mouse registration per process. An existing
registration takes precedence over a Game IO request.
[RegisterRawInputDevices](https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-registerrawinputdevices).

Focus loss, capture loss, menus, minimization and close requests end the
pointer interval. Handle `WindowPointerCaptureLost` or
`WindowFocusChanged False` by cancelling the gesture. Start another
relative interval in response to a fresh drag or a return from pause.
Call `setRelativePointerMode window False`
when switching to an application-owned menu. If you queue input yourself,
`discardPointerMotion` removes earlier pending deltas from an
`InputTimeline` while preserving other events and its accepted sequence.
[ClipCursor](https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-clipcursor),
[WM_INPUT](https://learn.microsoft.com/en-us/windows/win32/inputdev/wm-input).

## Prepare a window for a player or for capture

For an interactive startup, create a window with `withDeferredWindow`, prepare
your renderer and first scene, then call `showWindow`. For a capture or
rehearsal controlled through Studio or Replay, use `withWindowVisibility False`.
That window stays offscreen, pumps its own posted messages, and accepts inputs
from the take in the application loop. Offscreen windows still receive resize
and close events.

Run `cabal test input-laws` for portable input, focus and replay checks, and
`cabal run input-native` on Windows for the two-window queue, delayed receipt,
legacy views, thread affinity and burst checks. The native test uses lifecycle
messages for its own hidden windows.
