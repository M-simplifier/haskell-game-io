# Fixed-step replay

`GameIO.Replay` runs the same pure transition during live play and offline
capture. The transition receives a tick number, the inputs consumed there and
the current world. Presentation samples the state without feeding its own
frame time back into the simulation.

## Run a turn and sample it

```haskell
import Data.List qualified as List
import Data.Ratio ((%))
import GameIO.Replay

data Command = Steer Rational | EnterBasin

data Flight = Flight
  { heading :: !Rational
  , turnRate :: !Rational
  , basinEntry :: !(Maybe Tick)
  }

fly :: TickRate -> Step Command Flight
fly rate tick events world =
  let steered = List.foldl' apply world events
  in steered {heading = heading steered + tickTime rate 1 * turnRate steered}
  where
    apply plane (Steer speed) = plane {turnRate = speed}
    apply plane EnterBasin = plane {basinEntry = Just tick}

headingAt :: Rational -> Either ReplayError Rational
headingAt seconds = do
  rate <- mkTickRate 120
  tape <- tapeFromEvents rate
    [(0, Steer 1), (61 % 120, EnterBasin), (61 % 120, Steer (-1)), (91 % 120, Steer 0)]
  sample <- seek (fly rate) tape (Flight 0 0 Nothing) seconds
  pure (interpolate blendHeading sample)
  where
    blendHeading fraction a b = heading a + fraction * (heading b - heading a)
```

`headingAt 1` gives `Right (1 % 4)`. At `121 % 240` seconds it blends
ticks 60 and 61 halfway and gives `Right (119 % 240)`. Tick zero holds
the initial state. At an exact tick boundary a sample returns that tick's
state at both ends of the bracket and gives a fraction of zero.

Start a fresh `Playback` for each export and pass absolute timestamps such as
`frame % 30`, `frame % 60` or `frame % 120` to `advancePlayback`. Retain
the returned cursor for the next frame. With nondecreasing sample times it
evaluates each required tick once, even when several samples share a bracket.
`seek` evaluates from the initial state and accepts any nonnegative time.
The world continues to step after the final input. The export owns its end time.

The state at shared sample times follows from the same tape, initial state and
deterministic transition. Keep random seeds and scene changes inside the state
for this property. `EnterBasin` records entry at the existing global tick and
preserves the accumulated heading. A scene can derive its local elapsed time
by subtracting `tickTime rate entryTick` from session time. Blend continuous
values such as positions through `interpolate`. For a discrete choice such as
which basin to draw, use the earlier state until the boundary itself.

The previous and current state interpolation used for live presentation is
described in Glenn Fiedler's [Fix Your Timestep](https://gafferongames.com/post/fix_your_timestep/).

## Capture live input

Keep the cursor from `startLive`. On each poll, supply the event batch and an
absolute session time to `advanceLive`. Use one monotonic origin for the events
and for the clock reading taken after the poll. This is the assignment at
120 ticks per second.

| Event timestamp | First eligible tick |
| --- | ---: |
| Exactly zero | 1 |
| Greater than zero, through `1 / 120` inclusive | 1 |
| Greater than `1 / 120`, through `2 / 120` inclusive | 2 |

An event whose eligible tick has closed goes to the first open tick. Within
an open tick, earlier timestamps apply first, and equal timestamps retain their
arrival order. A tick closes when the live clock reaches its end. A live
recording keeps each event's original time and the tick on which it was
consumed. Events still waiting on the next tick remain in the cursor.

`afterState (liveBracket live)` is the newest simulated world. Render with
`interpolate` and `liveBracket` for smooth motion between the two completed
states. At startup both ends give the initial position. Once a tick has
completed, this presentation clock trails the live clock by one tick. Offline
sampling can evaluate ahead by a tick to sample the requested time directly.

`windowEventSince` converts a `TimedWindowEvent` to a session time and
preserves its sequence number. For a native `ObservedWindowEvent`, pass
`replayWindowEvent observation` to use its ordered estimate of occurrence.
`observedWindowEvent` and `observedQueueTiming` retain the receipt stamp and
queue information for diagnosis. Pass whole `TimedWindowEvent` values to
`reduceInput` to retain held state and ordered edges.

Win32 reports when a queued message was posted. The projected stamp has the
resolution of the Windows tick clock and may be earlier than the beginning of
the session. A callback without a queue stamp uses its receipt time. Select
the session origin and the treatment of pre-session events in the caller.
[`MSG.time`](https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-msg)
and [Windows tick clock resolution](https://learn.microsoft.com/en-us/windows/win32/api/sysinfoapi/nf-sysinfoapi-gettickcount64)

Persist the tick rate and `tapeEvents (liveTape live)` with exact seconds
and their ordered ticks in the application's recording format. Load those
entries with `tapeFromApplied` and the same initial state. The supplied order
within each applied tick is authoritative when loading a recording.

## Place sound on the timeline

Build a `SampleRate` from the PCM stream rate. With an audio stream starting
at session time zero, `sampleAtTick` yields the first sample frame at or after
a transition. At 120 Hz with 44.1 kHz audio, the first two transition cues go
at frames 368 and 735. `sampleAtOrBefore` locates the frame containing a time.
`secondsAtSample` recovers the exact time of that frame's leading edge.

Use the applied tick for a sound caused by a state change. Use the reported
occurrence time when measuring input timing. A native audio stream has its
own origin and device position. Correlate its clock to the host when aligning
to live speakers or microphones. [WASAPI IAudioClock::GetPosition](https://learn.microsoft.com/en-us/windows/win32/api/audioclient/nf-audioclient-iaudioclock-getposition)
