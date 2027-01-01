# Last Platform

Open `last-platform.exe` to watch the station. The scene and its score
repeat every 24 seconds. Move the pointer across the image to change
the angle through the glass. Move it over the strip at the bottom to use
the controls. The strip fades while the scene is playing.

| Action | Control |
| --- | --- |
| Pause or resume | **Space** or the play button |
| Find a moment | Drag the timeline. Playback stays paused after scrubbing. |
| Step through a moment | **Left** or **Right** moves to the adjacent 60 Hz frame. |
| Return to the start | **Home** |
| Restore the automatic camera | **A** |
| Adjust the rain | Mouse wheel, **Up** and **Down**, or the Rain slider. **R** restores full rain. |
| Adjust the score volume | **−** and **+**, or the Volume slider. **M** toggles mute. |
| Save a photograph | **P** or the camera button |
| Pin the controls | **H** toggles between pinned and automatic. |
| Enter or leave full screen | **F11** |
| Close | **Esc** |

The native player fades the score in over 70 ms on start, resume and seek.
The volume slider and mute button use the same interval. Moving the slider
again during a fade redirects it from the current level. Pause takes effect
immediately. [How the mixer handles a fade](audio-validation.md#voice-gain)

Photographs go to `Pictures\Last Platform` in your home folder. Each
PNG records the scene, including your camera and rain choices, without
the transport strip. To use a different folder, launch with
`play --out PHOTO_DIR`.

## Photograph a particular moment

```powershell
.\last-platform.exe still --at 9.6 --size 1280x720 --out platform.png
```

The command samples the same scene as the preview and renders directly
to a PNG. The `--at` value is in seconds. Set `--rain` in `0..1` and
`--parallax` in `-1..1` to choose the conditions for the image. A
parallax value of `0` selects the automatic camera.

## Render a sequence and its score

```powershell
.\last-platform.exe capture --out take --at 8 --seconds 6 --fps 60 --size 1280x720
.\last-platform.exe sound --out take\score.wav --at 8 --seconds 6
```

`take` must be a new directory. Capture writes every frame as a
numbered PNG, beginning with `00000000-platform.png`. Frames are
sampled at `start + index / fps` up to the requested end. The sequence
and WAV continue from the beginning when they reach the end of the
24-second loop. Both commands default to the full loop starting at
zero. Capture defaults to 30 fps. The WAV is 48 kHz, stereo, signed
16-bit PCM, generated from the same score used in the preview. Neither
command opens a window or an audio output device.

`report.ndjson` in the capture directory describes the exact scene
time, render timings and PNG result of each frame. At 1280×720 the full
720-frame sequence can use several gigabytes. Use `still` or a short
capture when choosing a scene time and resolution.

## Check playback and measure rendering

```powershell
.\last-platform.exe check --out checks.ndjson
.\last-platform.exe bench --seconds 2 --fps 60 --size 1280x720 --out bench.ndjson
.\last-platform.exe play --mute --hidden --seconds 1 --report preview.ndjson
```

`check` exercises the loop, exact frame stepping, photo time, drag
release, control bounds and PCM timing without opening the window or
audio device. The hidden preview exercises the native window renderer
with audio disabled. `bench` runs after a warm-up frame and records
offscreen CPU and GPU measurements separately. Use `--lockstep` if
each frame must complete before the next one is submitted.

In PowerShell, use `Start-Process -Wait -PassThru` for a GUI-subsystem
build when the next command depends on the result of the previous one.
For example, this records the process exit code after the image is ready.

```powershell
$job = Start-Process .\last-platform.exe -Wait -PassThru -ArgumentList @(
  'still', '--at', '9.6', '--out', 'platform.png'
)
$job.ExitCode
```

From a source checkout, `cabal run exe:last-platform -- help` prints all
options. The default gain in the preview is 0.48. Use `play --mute`
for a silent visible preview, or `play --volume 0.2` to choose a
different starting gain.

If the audio worker reports a recoverable device loss, the preview requests
a new endpoint once per second until the worker reconnects. A permanent
failure leaves the film running silently. With `--mute` the preview never
opens a device.

For a quiet test with an active audio device, run
`play --volume 0 --seconds 26 --report loop.ndjson`. Leave the volume
at zero throughout. The preview opens a window and mixes the score at
zero gain through a complete loop. The report includes the cumulative
WASAPI counters in `endpoint`, or `null` if no endpoint opened.
`emptyQueue` counts observations of an empty device queue. `pastPadding`
counts packet service times longer than the remaining nonzero padding.
`pastPeriod` compares packet service with one device period. See
[audio validation](audio-validation.md) for the limits of these counters.

## Follow the shot through the renderer

[Blocking](../examples/station/Actor/Blocking.hs) gives the reflection a
different sense of time. At 10.55 seconds both hands reach the glass.
Look for a change in the notes in [Nocturne](../examples/station/Nocturne.hs).
Try stepping through the second train with the rain at zero.

[Platform](../examples/station/Platform.hs) connects eleven passes. Follow
the reflected platform, the second world and the light's depth map into
the main view. [Weather](../examples/station/Platform/Weather.hs) uses one
indexed field of 19,600 streaks. [Lens](../examples/station/Lens.hs) places
4,200 drops on the glass with [optical thickness](transparency.md).
The two fields share mesh data within each draw. Their positions live in
shader expressions. [Atmosphere](atmosphere.md) explains the fog integration.
The [lighting guide](lighting.md) isolates the shadow and material model
in a much smaller scene.

## Frame times

```powershell
cabal run last-platform -- bench --lockstep --seconds 24 --fps 60 --size 1920x1080 --out station.ndjson
```

The [measurements](last-platform.csv) cover three runs at each size on
Windows x64 with GHC 9.14.1 and an RTX 3050 6GB Laptop GPU. Each process
rehearsed the shot, sampled the full loop at 1,440 times and waited for
each GPU submission before starting the next. The host interval starts
before submission preparation and ends at fence observation. GPU timestamps
overlap that interval. The runs omit window presentation, audio, readback
and PNG writing. These numbers cannot predict display latency.

The table gives the three `release` runs at each size. Durations are in
milliseconds. The last column counts host intervals longer than 1/60 s.
The p99 is the value at rank 1,426 when sorted shortest first.

| Output | Run | GPU median | GPU p99 | Host median | Host p99 | Host max | Over |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1152×648 | 1 | 3.059 | 4.556 | 4.338 | 13.589 | 27.789 | 5 |
| 1152×648 | 2 | 3.616 | 5.369 | 4.838 | 18.634 | 46.439 | 18 |
| 1152×648 | 3 | 3.556 | 5.334 | 4.560 | 7.655 | 36.583 | 1 |
| 1920×1080 | 1 | 6.037 | 9.681 | 8.306 | 50.433 | 124.807 | 188 |
| 1920×1080 | 2 | 5.909 | 8.757 | 7.015 | 13.340 | 24.456 | 7 |
| 1920×1080 | 3 | 6.036 | 8.767 | 6.959 | 9.962 | 15.067 | 0 |

Each `release` run was paired with a `prior` build of the same scene.
The order varied by pair. The CSV also includes the three unpaired
`first` runs of the revised code at each resolution. Other work ran on
this computer. Host intervals reached 147.732 ms in that first series.
The variation is too large to promise a fixed frame rate or attribute
the overall timing differences to the code changes.

One cost recurred at predictable sample numbers. A deferred read of
the initial scene time kept a reference to the head of the job list,
including pictures that had already been drawn. The revised runner reads
that time before rendering. The renderer also returns pass counters
directly and evaluates timestamp differences before storing them.
Look at the `encode_ns` column for frame 756 at 1080p. The interval
dropped from 28.74–44.24 ms to 0.42–0.52 ms in the paired runs.
At 1152×648 the recurring spike was at frame 758, where command
encoding went from 28.12–36.23 ms to 0.91–0.97 ms.

For a separate memory check, append `+RTS -Sstation.gc -RTS` to the
command above and use a fresh output path. GHC reported maximum heap
residency of 42,723,344 bytes in the earlier build, 37,847,824 bytes
after the report changes alone and 11,694,464 bytes with the strict
start time as well. The last figure includes loading the scene.
The runner still stores a measurement for each submission.
For a separate investigation in Tidal Glass see
[frame pacing](frame-pacing.md).
