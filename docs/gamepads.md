# Pick up a controller

Open **gamepads.exe** from the Windows ZIP or run `cabal run gamepads`.
Keep the window in front. Release the sticks, triggers and buttons together
until your row reads **READY**. Press Esc to exit.

![Synthetic example with one active pad, one waiting, one idle and one empty slot.](../site/assets/gamepads.png)

In this simulated example, player two plugged in with Y held and the right
trigger partly down. The orange **RELEASE** row shows what to let go.
White rings and marks show the physical positions. Solid dots and filled
bars show the values reaching the game. **OFFLINE** means this window has
no sample for that slot. When the window loses focus, all rows go offline.

## Try the three works

| Work | Move | Buttons |
| --- | --- | --- |
| Tidal Glass · `gameio.exe` | Steer with the left stick or D-pad | A or Start pauses and resumes. LB and RB cycle lenses. X saves a photo and take. Y replays the take. |
| Last Platform · `last-platform.exe` | Pan with the left stick. LT lightens the rain and RT strengthens it. | A pauses and resumes. D-pad left and right step one frame. LB and RB step a second. X takes a photo. Y centres the camera. |
| Sunbreak · `sunbreak.exe` | Move the divider with the left stick or nudge it with D-pad left and right. | A alternates the two full images. |

Tidal Glass gives keyboard input priority on each axis. The first slot
steering supplies the pad vector. Last Platform follows the first player
to operate it until disconnection or loss of focus. Each work still accepts
its keyboard and pointer controls.

## Move an application from 0.3

Recompile against 0.4. Polling starts **off** for every window. Existing
poll functions, clocks and take files work as before. If you match every
constructor, add `WindowGamepad slot sample` to handlers for raw events
and `InputGamepad slot change` to handlers for reduced input. Applications
that ignore pads can keep their state in those branches. A manual native
link outside Cabal needs `-lxinput1_4` with the other Win32 libraries.

Enable gamepads once on the window thread before the first poll. Pass
`initialInput` to the first step, then keep the returned state. This example
reads player one's steering and counts every observed press, even if the
player already released A by the end of the tick.

```haskell
import GameIO.Input
import GameIO.Platform qualified as Window

enable :: Window.Window -> IO ()
enable window = Window.setGamepadInput window True

step :: InputState -> [TimedWindowEvent] -> (InputState, (Float,Float), Int)
step previous events =
  let (next, changes) = reduceInput previous events
      presses = [() | (_,InputGamepad Pad1 change) <- changes, buttonPressed PadA change]
  in (next, leftStick (gamepad next Pad1), length presses)

pump :: Window.Window -> InputState -> IO (InputState, (Float,Float), Int)
pump window state = step state <$> Window.pollWindowEventsStamped window
```

For fixed ticks, [schedule the events](input.md) before calling `step`.
For a custom backend, construct a `PadSample` and use `stepPad` directly.
The [monitor source](../examples/Gamepads.hs) illustrates the raw and
reduced views together.

## Decide when a control is live

- `WindowGamepad slot (Just sample)` reports a new reading. The first
  reading after connection or refocus must be neutral to arm immediately.
  Otherwise `padConnected` is true and `padReady` stays false until a
  neutral reading. A held button cannot confirm a choice on return.
- `padBefore` and `padAfter` describe a single change. Query `buttonHeld`
  on a state and `buttonPressed` or `buttonReleased` on a change. A steady
  stick generates no repeats. Use the current state each tick for movement.
- `WindowGamepad slot Nothing` cancels that slot on disconnect, read
  failure or disabling polling. A cancellation never fires a release action.
  On `InputCancel FocusLost`, clear application gestures for **all** slots.
  The reducer has already reset them. There are no individual pad releases.
- Both sticks use radial dead zones with positive X right and positive Y
  up. The remaining travel reaches one, including at a diagonal. The two
  triggers range independently from zero to one. Defaults are 7849 and
  8689 stick units, and 30 trigger units. For a worn stick, try
  `deadZones 9200 9200 35` and supply the result of a successful calibration
  to `reduceInputWithDeadZones` or `stepPadWith`. Replay with the same settings.

## What the clock means

Windows x64 uses [XInput 1.4](https://learn.microsoft.com/en-us/windows/win32/xinput/xinput-versions).
Only controllers exposed through XInput are supported. Slots Pad1 to Pad4
are positions, not stable device identities. The backend is input-only.

After pumping window messages, the focused window calls
[XInputGetState](https://learn.microsoft.com/en-us/windows/win32/api/xinput/nf-xinput-xinputgetstate)
once per connected slot. Empty slots are checked once per second. Raw changes
receive host stamps in slot order, without a Win32 queue timestamp. A tap
or unplug and replug entirely between two polls can go unseen. The
[portable reducer](../src/GameIO/Input/Gamepad.hs) can replay observed
samples but cannot recover changes that were never sampled.

## Check it without a controller

```powershell
cabal test input-laws gamepad-native replay-laws studio-laws
cabal run input-native
cabal run gamepads -- --demo controls.png
cabal run sunbreak -- --check
cabal run last-platform -- check --out station.ndjson
```

The native suite checks the [controller layout](https://learn.microsoft.com/en-us/windows/win32/api/xinput/ns-xinput-xinput_gamepad)
with fixed bytes, simulates connection changes and reads all four Windows
slots once. The monitor's demo uses synthetic input and a new output path.
The studio test compares 1,000 live frames with a newly imported recording.

To check a physical controller, start with A held. Look for **RELEASE**,
let go and press again. In Last Platform, hold the stick while changing
windows. Return with A held, let go, then press it once to pause. Unplug
while panning and check that the view stops moving. Repeat with another
slot. These steps exercise the hardware and driver beyond the automated tests.
