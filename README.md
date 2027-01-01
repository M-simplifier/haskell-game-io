# Haskell Game IO

Describe a world, the light that reaches the camera and the sound that reaches
the player in Haskell. Run the same scene in a window, photograph a single
tick from five angles, or follow the depth of a pixel through the renderer.

[**Watch Last Platform**](https://m-simplifier.github.io/haskell-game-io/last-platform-en.html) ·
[**Windows x64 download**](https://github.com/M-simplifier/haskell-game-io/releases/tag/v0.4.4.0) ·
[**日本語の技術解説**](https://m-simplifier.github.io/haskell-game-io/implementation.html)

Use [GitHub Issues](https://github.com/M-simplifier/haskell-game-io/issues) for
bug reports, feature requests and discussion. This is our only feedback channel.
The maintainers implement changes themselves. We do not accept external pull
requests, code or patches. [How to report a problem](CONTRIBUTING.md)

不具合の報告、機能の要望、議論は [GitHub Issues](https://github.com/M-simplifier/haskell-game-io/issues) でのみ受け付けています。
変更は保守チームが自ら実装します。外部からのプルリクエスト、コード、パッチは受け付けていません。
[報告の書き方](CONTRIBUTING.md)

## Fade a playing sound · 0.4.4.0

At 48 kHz, `rampVoiceGain voice 0 2400` fades a loop or stream to silence
in 50 ms. Change your mind halfway through? Call `rampVoiceGain voice 1 2400`
to come back up from the level the mixer reached. The playback cursor keeps
moving. [Try the fade and check when it finishes](docs/audio-validation.md#voice-gain).

## Moving models far from the origin · 0.4.3.0

If shadows flicker on a moving object far from the origin, build
`camera <- relativeCamera lens eye forward up` once per view. For each
mesh with local vertices, pass `projectModel camera model` as its draw
matrix. The model and camera translations cancel before rotation.
[Compare the same motion at the origin and 14 km away](docs/relief.md#moving-models).

## Contact shadows in motion · 0.4.2.0

A narrow strip can leave several dark lines on a nearby wall. Switch to
`R.withStableRelief renderer` to keep the shadow close to the strip.
Wide recesses get less shade. Existing calls keep their original look.

For vertices already in world space, use `S.projectPosition near far eye point`
in the vertex shader. [Compare contact paths and test a 14 km translation](docs/relief.md#contact-in-motion).

## Contact shadows · 0.4.1.0

The blue strip floats above the card. The orange fold touches it.
Compare the shadow beside each edge.

[![Left, the original contact shading. Right, the shadow on the card stays at the fold and clears around the strip.](site/assets/contact.png)](docs/relief.md#choose-a-contact-mode)

Use `R.withReliefMode renderer R.TightContact` for the image on the right.
Existing calls to `R.withRelief renderer` keep the original shading on the left.
[Render the comparison and measure both edges](docs/relief.md#choose-a-contact-mode).

## Gamepads · 0.4.0.0

Try the left stick in **Tidal Glass** to steer, in **Last Platform** to
move the camera, or in **Sunbreak** to slide the divider. Release the
controls once after connecting or returning to the window.

[![Gamepad monitor with simulated input. The second player is holding Y and the right trigger while connecting.](site/assets/gamepads.png)](docs/gamepads.md)

Open `gamepads.exe` to see four XInput slots. The white ring shows the
stick position and the solid dot shows what reaches the game. The orange
row above is waiting for neutral. The other players can keep playing.

[Read the controls and the 0.3 migration guide](docs/gamepads.md).
Polling is opt-in. Exhaustive matches on `WindowEvent` and `InputChange`
need a new case. Existing take files keep the same format.

## Sunbreak

[![The sun catches a train crossing a hillside of observatories at dusk.](site/assets/sunbreak.webp)](https://m-simplifier.github.io/haskell-game-io/en.html#release)

Open `sunbreak.exe` in the [Windows package](docs/windows-package.md).
Move the pointer across the bridge. Compare the feet of the columns,
the distant rooftops and the sun breaking through the dome. Space switches
between the two full views. You can also [slide the divider in a browser](https://m-simplifier.github.io/haskell-game-io/en.html#release).

* Feed linear colour and depth to [Relief](docs/relief.md) to draw contact
  shading, haze and light shafts in one pass.
* Draw [fine emissive lines](docs/line-coverage.md) that stay visible as
  the camera turns. The filter works in the world pass without frame history.
* [Replay shadow casters](docs/renderer.md#replay-a-list-from-the-light)
  with their original displacement, cutouts and depth tests. Skip blended
  geometry and colour shading in the shadow pass.

Try the lighting and line examples from a checkout on Windows.

```powershell
cabal run sunbreak -- city.png original.png
cabal run line-coverage-check -- --capture lines.png
cabal run shadow-check -- --bench
```

## Last Platform

[![A traveller and her reflection reach for each other across a sheet of glass.](site/assets/platform.webp)](https://m-simplifier.github.io/haskell-game-io/last-platform-en.html)

The last train passes. My reflection lifts her hand before I do.

Extract the [Windows package](docs/windows-package.md) and open
`last-platform.exe`. Move the pointer to lean closer, turn the wheel to
change the rain, or press **Space** and step with the arrow keys.
Press **P** to save a photograph. The film loops every 24 seconds.
The online player stacks two synchronized recordings in the same video
so you can wipe between wet and dry. The native player renders each frame
from [the scene](examples/station/Platform.hs) and synthesizes
[the score](examples/station/Nocturne.hs).

Try these shots from a source checkout on Windows x64.

```powershell
cabal run last-platform -- still --at 10.55 --size 1920x1080 --out glass.png
cabal run last-platform -- still --at 10.55 --size 1920x1080 --rain 0 --out clear.png
cabal run beacon -- 3.2 lamps.png
```

* Give [two actors different clocks](docs/animation.md) and watch the
  hands meet in [Blocking](examples/station/Actor/Blocking.hs).
* Pass a Haskell record to [both shader stages](docs/program.md). Shape
  the scene with [parametric meshes](docs/geometry.md). Put
  [rain in the air](docs/field.md), [mist over the tracks](docs/atmosphere.md)
  and [overlapping droplets on the pane](docs/transparency.md).
* [Measure a full take](docs/last-platform.md) or record a sequence with
  its 48 kHz stereo soundtrack.

## Follow the shadows in Beacon

[![A porcelain rabbit watches a brass orrery beneath a clock.](site/assets/beacon.webp)](https://m-simplifier.github.io/haskell-game-io/implementation-en.html#beacon)

Follow the shadow of a clock hand across a porcelain ear. The
[lighting guide](docs/lighting.md) shows where to move a lamp, change
the glaze and inspect the sun's depth map in [Beacon.hs](examples/Beacon.hs).

## Fly Tidal Glass

[![Tidal Glass. A blue winged pilot flies through a turning brass orrery toward an eclipse.](site/assets/eclipse.webp)](https://m-simplifier.github.io/haskell-game-io/)

Extract the entire [Windows package](docs/windows-package.md) and open
`gameio.exe`. The first launch synthesizes the score and rehearses both
worlds. Steer with **WASD**. Press **Space** under the great fin, drag to
move the camera around a frozen wave and use **.** to advance 1/120 second.
Try **3** just after the crossing. Press **P** to keep a clean photograph,
its time and an editable take. **Esc** closes the window.

To work without opening a window or using the speakers, run these commands
in the extracted directory. Give each run a new output directory.

```powershell
.\gameio.exe check
.\gameio.exe take --out flight
.\gameio.exe capture --input flight/scene.take --at 1199/120,10,1201/120 --views chase,side,reverse --out contact
.\gameio.exe inspect --at 10 --out layers
.\gameio.exe sound --out score
```

Open `layers/index.html` to follow the seven passes. Tools can read
`report.ndjson` and `gameio schema`. Give a collaborator a camera track
with `--camera` and their edit cannot steer the pilot. The [studio
guide](docs/studio.md) covers replay, track validation, archival rendering,
paced capture, timing reports and building a desk for your own world.

## Draw your first picture

Use GHC 9.14.1 and Cabal on Windows x64. The first example writes a PNG
from two Haskell shaders. The second opens a window with a clickable marker,
keyboard input and a synthesized tone. The last launches the full studio.

```powershell
cabal run ripple -- waves.png
cabal run getting-started
cabal run gameio -- play
```

In [Ripple.hs](examples/Ripple.hs), two sources make waves in a floating-point
image. A second pass maps the crests to gold. The expression that reads
the water also tells the compositor what must be ready first.

```haskell
ripple :: Screen Float -> Screen Texture -> (Int,Int) -> Float -> Picture LayerName
ripple field printInk size time = Picture
  [Layer Water RGBA16Float Full (pure (screen field size time))]
  (screen printInk size <$> colorOf Water)
```

Use `photograph` for RGBA8 pixels, `present` to draw into a swapchain,
or `submitPhotograph` to collect a result later. Change the sampling time
without changing the frame graph. [Walk through a picture](docs/compositor.md)
or [read the full flight](examples/tidal/Tidal.hs).

## Use it in a game

Add this checkout to your project's `packages` and `haskell-game-io` to the
game's `build-depends`. For a smaller dependency surface, select components.

| Cabal component | What to use it for |
| --- | --- |
| `haskell-game-io:core` | [Graph planning](docs/compositor.md), [typed shaders](docs/shaders.md), [motion and skinning](docs/motion.md), [visibility](docs/visibility.md), [input](docs/input.md), [replay](docs/replay.md), text, image codecs, UI and take editing |
| `haskell-game-io:graphics` | [Vulkan submission and lifetime](docs/renderer.md), [depth through an opening](docs/aperture.md), screen filters, Win32, text drawing and capture |
| `haskell-game-io:audio` | [Sample-indexed synthesis](docs/score.md), mixing, WAV, MP3, Ogg Vorbis and WASAPI |

The default library re-exports the modules of all three. When using only
the graphics component, also depend on `:core` to import the portable modules.
See [GettingStarted.hs](examples/GettingStarted.hs) for the local mixer.
The optional `gameio-audio-worker` gives `openIsolatedAudio` its own process.

**Moving from 0.2.** Allow 0.3 in your package bounds. Add `WorldField`
to exhaustive matches on `WorldDraw` and `ModuloU` to matches on
`UnsignedOp`. New vertex expressions can read `InstanceIndex`. The
`RightShift` result is defined as zero for counts of 32 or more on the
host and the GPU. Code that already supplies per-instance records can
keep doing so. Use [fields](docs/field.md) when the shader can generate
each instance from its index and common inputs. In Windows packages
both players now live under `Haskell-Game-IO-Studio`.

**Moving from 0.1.** Update any Cabal upper bound below 0.2, then check
exhaustive pattern matches on extended public types and the [wheel-event
fix](docs/input.md). Existing frame and render-pass calls remain available.
For moving crowds, reuse an instance template and supply a generator.
On one RTX 3050 Laptop, 200 frames with 4,096 changing instances took
281.6 ms rebuilding the old buffers and 23.5 ms using `WorldGenerate` with
two slots. Keeping the rebuild pattern on the new synchronous path took
283.5 ms. [Read the comparison and its limits](docs/renderer.md).

## What runs where

All application, renderer, binding, shader compiler, DSP, demo geometry and
score code is Haskell. The implementation calls Win32, XInput, Vulkan and WASAPI
directly through the FFI. It emits SPIR-V from typed expressions. Builds
use the GHC toolchain and its runtime, including generated stubs. Execution
also needs the operating system and a GPU driver. Packaging, independent
test fixtures and the website have their own tooling.

Native execution targets Windows x64. Vulkan 1.3 with dynamic rendering
and D32 is required. Window presentation also requires compatible graphics
and presentation plus the KHR or EXT surface and swapchain maintenance1
extensions. Offscreen rendering needs no window. The portable library can
be built on its own with `cabal build lib:core`.

Text supports TrueType fonts and collections and OpenType CFF 1 outlines.
Horizontal layout uses Unicode scalar clusters and has limited shaping.
The image codecs cover PNG including Adam7, baseline and progressive
Huffman JPEG, and uncompressed BMP with bitfields. Tidal Glass uses a planar
reflection with wave distortion and sorted transparency. Reflections omit
the pilot and individual sparks. Intersecting transparent surfaces can
require splitting or a custom compositing pass.

## Verify the build

```powershell
cabal build all
cabal test all
cabal run renderer-check
cabal run compositor-check
cabal run shader-check
cabal run aperture-gpu
cabal run relief-gpu
cabal run line-coverage-check
cabal run shadow-check
cabal run sunbreak -- --check
cabal run visibility-gpu
cabal run motion-gpu
cabal run input-native
cabal run gamepads -- --check
cabal run studio-native -- test-flight
cabal run last-platform -- check
cabal run program-check
cabal run atmosphere-check
cabal run lighting-check
cabal run transparency-check
cabal run field-check
```

[Frame timings and raw samples](docs/performance.md) ·
[Late frames](docs/frame-pacing.md) ·
[Design contracts](docs/design-contracts.md) ·
[Audio measurements](docs/audio-validation.md) ·
[Image compatibility](docs/image-compatibility.md) ·
[JPEG comparisons](docs/jpeg-validation.md)

Game IO and its original scenes are [MIT licensed](LICENSE). Keep the
[codec notices](licenses/audio-codecs.txt) and review the [Windows
redistribution notes](docs/windows-package.md) before shipping a binary.
