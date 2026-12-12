# Studio

Fly, stop on a gesture and take it apart. Tidal Glass runs for twenty seconds.
At 5 s the pilot slips below a fin. At 10 s the pilot crosses the opening.
The chase camera crosses later, then swings around to see the sea again.

On Windows x64 with a Vulkan driver, build once and keep the executable path.

~~~powershell
cabal build exe:gameio
$game = cabal list-bin exe:gameio
& $game play
~~~

Only **play** opens an interactive window or plays sound. Running the executable
without arguments starts play. Use **play --mute** for a silent session. The
other commands never poll desktop input, open an audio endpoint or touch a
normal game save. **capture**, **inspect** and **bench** use an offscreen Vulkan
renderer without a window. **trace**, **check**, **take** and **schema** need
no graphics device. The executable itself targets Windows.

## Direct a shot

| Gesture | Result |
| --- | --- |
| WASD or arrows | Bank and climb against the current. Release to glide back. |
| Space or the left transport button | Freeze or resume the world. The camera is still live while frozen. |
| Drag in the picture, wheel | Orbit around the pilot and change magnification. |
| Right drag, or drag along the rail | Scrub the whole loop on the 120 Hz grid. |
| Comma, period | Move by one simulation tick and pause. |
| Hold Shift | Run at quarter speed. |
| 1–5 or the five angle buttons | Chase, orbit, reverse, side, follow. Follow stays forward through the turn. |
| Tab, 0 | Cycle angles, or reset the lens and trim. |
| R, Backspace | Replay the edited take, or revert to the take loaded at launch. |
| P or the shutter button | Save a clean PNG, the editable take and the exact shot record. |
| F11, Esc | Toggle borderless full screen, or exit. |

Move the mouse to bring back the controls. The gold diamonds mark 5, 10 and
15 s. Marks above the rail show flight inputs, those below show camera edits.
The timeline keeps edits across loops. Scrubbing changes where new edits go.
Replaying a take reconstructs the flight and camera on the scene clock.
Pauses, scrubbing and time spent studying a shot are outside that clock.

~~~powershell
& $game play --out my-flight
& $game check --input my-flight/scene.take
& $game trace --input my-flight/scene.take --at 1199/120,10,1201/120
& $game capture --input my-flight/scene.take --at 10 --views chase,side,reverse --out angles
& $game inspect --input my-flight/scene.take --at 10 --views side --out layers
~~~

With **--out**, play saves the final take on normal exit and logs presentation
attempts and completed submissions to **live.ndjson**. Each shutter press makes
a separate subdirectory. Without **--out**, the shutter writes a new
**tidal-...** directory in the current working directory. The shutter saves the
picture without the controls. Its **report.ndjson** gives the exact time to pass
back to **--at**. Inspect opens no viewer. Open its **index.html** locally to
follow a frame through the intermediate images, depth, storage and timings.

Use a **new** output directory for every run. Its parent must exist. A failed
command can leave partial evidence there. Existing directories are refused.
Independent processes can share input files and write to distinct directories.
They still compete for device, CPU, memory and disk bandwidth.

## Give a collaborator one job

~~~powershell
& $game schema
& $game take --out original
& $game check --input original/scene.take
~~~

**schema** prints one JSON object with the desk header, track domains and
units, example, and commands. **take** supplies an editable example when given
no inputs. With inputs it writes a merged take. Omit **--out** to print the
take as text. The format is UTF-8. Blank lines and comments after # are allowed.
Save the following as **angle.take**.

~~~text
gameio-take 1 tidal-glass 120
# Start facing forward. Ease down to wing height and pull back out.
0 lens follow
7 pitch 0
9.7 pitch 0.14
11.5 pitch 0
7 zoom 1
10 zoom 0.84
12 zoom 1
15 lens reverse
~~~

~~~powershell
& $game take --input original/scene.take --camera angle.take --out revision
& $game capture --input revision/scene.take --at 9.8 --frames 13 --fps 30 --out near
& $game play --input revision/scene.take --at 8
~~~

Send the desk description and a few sample records to the collaborator. Admit
their returned file through **--camera** for camera keys or **--pilot** for
flight inputs. A flight input such as **9 rudder 0.5** in a camera file rejects
the entire edit. **--input** admits both kinds. The application holding the
files chooses the scope. The take contains data only and cannot request
filesystem access, launch a process or change command options.

Each row contains **seconds track value**. Seconds can be integers, finite
decimals or fractions. Use **1199/120** to address one tick before the crossing.
The optional fourth column for inputs is the actual tick that consumed the
event. Without it the first tick ending at or after the given time consumes it.
Time zero belongs to tick 1. A later explicit tick preserves a late arrival.
A tick before the event, an unknown channel or a value outside the desk is an
error. Inputs on the same tick retain file order. A later camera key at the
same time on the same track wins. Files are applied in the order **--input**,
**--pilot**, **--camera**. These are additive edits. Remove unwanted earlier
rows when replacing a whole gesture.

**rudder** and **lift** are held axes from −1 to 1. The simulation integrates
momentum at 120 Hz. **yaw** and **pitch** are in radians, **zoom** is a ratio.
The three numeric camera tracks ease between keys. Before the first key the
base camera is unchanged. Hand movements use separate **hand-yaw**,
**hand-pitch** and **hand-zoom** rows held from their exact time. These override
the corresponding smooth tracks from their first key onward so a later drag
can never rewrite a previously seen camera move. **--views** overrides the
angle while keeping the same trim, zoom and world.

## Compare pictures, timing and sound

~~~powershell
& $game capture --at 9 --frames 121 --fps 60 --size 800x450 --out archive
& $game capture --at 9 --frames 121 --fps 60 --size 800x450 --async --out paced
& $game bench --at 9 --frames 121 --fps 60 --size 800x450 --lockstep --out crossing
& $game bench --at 9 --frames 121 --fps 60 --size 800x450 --sampling native --out throughput
& $game sound --at 9 --frames 120 --fps 60 --out score
~~~

The sample schedule is exact. Sample *i* is at *start + i/fps*, starting at
zero. **--at** also accepts a strictly increasing list of independent times
when **--frames** is absent. One time serves every requested camera. Each
**sample** record has position, velocity, wing tips, roll (**bank**), pitch,
wing phase, camera, bracketing ticks, interpolation and the 48 kHz sample at
or before that instant. Distances are metres, angles radians, +Y is up and
flight advances along −Z.

| Command | What it measures or writes |
| --- | --- |
| capture | Save every requested PNG. Wait when both capture slots are busy. |
| capture --async | Pace submissions by scene time. Still render a shot if both image slots are busy and mark its image as dropped. |
| bench | Submit as fast as the renderer allows. The requested fps sets the sample spacing. |
| bench --lockstep | Wait for completion after each picture. Use this when comparing individual frame costs. |
| sound | Write stereo **scene.wav** from the same flight. The range is [round(start × 48000), round(end × 48000)), with ties to even. |
| check | Compare common poses at 30/60/120 fps, reload the canonical take and check the crossing. |

**sound** defaults to the full twenty seconds from zero. The wind and spray
depend on the pilot. Changing the camera alone leaves the sound unchanged.
For video use the same start, fps and frame count for capture and sound.
No hardware playback latency is inferred from an offline sample position.

The default sampling is **fine**. **native** keeps the internal image at the
output size. Check **renderExtent** before comparing performance. PNGs use
the library encoder and can take substantial disk space. Frame zero at a
side camera writes **00000000-side.png**. The paced mode bounds outstanding
readbacks and PNG writes to two combined. A capture failure is reported
separately from a deliberate drop and exits nonzero.

For file-producing commands stdout contains a JSON receipt pointing to
**report.ndjson**. **take --out** writes only **scene.take**. Without an
output directory **trace**, **check** and **bench** stream their report to
stdout. **capture**, **inspect** and **sound** create a fresh directory if one
was omitted. Errors go to stderr as JSON with a nonzero exit code. Use
**code** for the category and **file**, **line** and **track** for a rejected
edit when available. For example, an input in a camera file reports
**outside-scope** and the rejected track.

* Join **sample** and **frame** by **frame** and **view**. **serial** identifies
  the native submission. The capture object tells you which file exists.
* **setup** separates loading and rehearsal. By default the renderer rehearses
  four actual pictures at 0, 5, 10 and 15 s. **--cold** skips that step. A
  driver may still have cached earlier compilations.
* **calibration** gives the host monotonic clock origin and paired-read cost.
  Frame timing fields ending in **NSec** are nanoseconds. Summary distributions
  use nearest-rank percentiles. Use **durations.cpuStartToFenceObserved** in
  lockstep and **durations.gpuFrame** where hardware timestamps are available.
  The simulation is sampled before the timed rendering run. CPU observation
  of a signalled fence can lag the GPU, especially in pipelined runs.
* **live.ndjson** records queue-time estimates when available, receipt and
  ordered occurrence times, accepted edits by event sequence, and presentation
  and completion by serial. Host readings are monotonic nanoseconds. Scene
  times can stop or jump during editing. **simulationDelayNSec** measures
  scene time from a cue to its applied tick. It excludes queue and screen
  latency. A returned present call does not measure physical scan-out.
  Unavailable observations are JSON null. Logging itself adds work.

## Bring the desk into another game

Register only the actions and lens edits that make sense for the game.
This complete pure example uses the public **core** library.

~~~haskell
module Example (preview) where

import Data.Bifunctor (first)
import qualified GameIO.Replay as R
import qualified GameIO.Studio as S

preview :: String -> String -> Either S.Issue [(Int,Float)]
preview flight camera = do
  rate <- first S.ClockError (R.mkTickRate 120)
  panel <- S.desk "counter" rate 2
    [ S.Input "points" (S.Range "count" 0 8) round
    , S.Camera "crop" (S.Range "ratio" 0 1) S.Linear const
    ]
  base <- S.readTake S.InputOnly flight (S.emptyTake panel)
  take1 <- S.readTake S.CameraOnly camera base
  let times = [0,1/2,1,3/2,2]
      step _ changes value = value + sum changes
  states <- S.samples step 0 take1 times
  lenses <- traverse (\t -> S.direct take1 t 0) times
  pure (zip (map R.afterState states) lenses)
~~~

Both files start with **gameio-take 1 counter 120**. Use **0 points 4** in the
first and **0 crop 0**, **2 crop 1** in the second. The five results progress
from **(0,0)** to **(4,1)**. A narrower authority can use **S.Only** with a
nonempty list of track names. The desk and take hide their constructors.
Untrusted rows enter through **readTake** or **insertCues**.

For rendering, use the **graphics** library. Supply a **Picture** per
**GameIO.Studio.Native.Job** with a frame index, a lowercase view slug and
the exact time. Use **runFrames** with an existing renderer and compositor
and select **Archive**, **Realtime**, **Benchmark** or **Lockstep**. Each
frame/view pair must be unique and times must be nondecreasing. Inspect the
typed report or serialize **runRecords** with **encodeJSON**.
[Director.hs](../examples/tidal/Director.hs) shows input admission, transport
and the reusable replay cursor. [Main.hs](../examples/tidal/Main.hs) shows
resource ownership and reporting. See [the replay clock](replay.md) and
[the compositor](compositor.md) for the lower-level contracts.

~~~powershell
cabal test studio-laws
cabal run exe:studio-native -- test-pictures
~~~

The second check needs a Windows GPU with swapchain readback. It uses a hidden
window, synthetic events and the same editor and overlay as play. It checks
241 presentations, nine PNG round trips and the saved take. It never injects
desktop input or opens a sound device. It cannot judge human control feel.
