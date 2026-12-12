# Haskell Game IO

Describe a world, the light that reaches the camera and the sound that reaches
the player in Haskell. Run the same scene in a window, photograph a single
tick from five angles, or follow the depth of a pixel through the renderer.

[**Explore the four-camera film**](https://m-simplifier.github.io/haskell-game-io/) ·
[**Windows x64 download**](https://github.com/M-simplifier/haskell-game-io/releases/tag/v0.2.0.0) ·
[**日本語の技術解説**](https://m-simplifier.github.io/haskell-game-io/implementation.html)

[![Tidal Glass. A blue winged pilot flies through a turning brass orrery toward an eclipse.](site/assets/eclipse.webp)](https://m-simplifier.github.io/haskell-game-io/)

## Fly Tidal Glass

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
score code is Haskell. The implementation calls Win32, Vulkan and WASAPI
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
Huffman JPEG, and uncompressed BMP with bitfields. The demo uses a planar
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
cabal run visibility-gpu
cabal run motion-gpu
cabal run input-native
cabal run studio-native -- test-flight
```

[Frame timings and raw samples](docs/performance.md) ·
[Design contracts](docs/design-contracts.md) ·
[Audio measurements](docs/audio-validation.md) ·
[Image compatibility](docs/image-compatibility.md) ·
[JPEG comparisons](docs/jpeg-validation.md)

Game IO and the original demo are [MIT licensed](LICENSE). Keep the
[codec notices](licenses/audio-codecs.txt) and review the [Windows
redistribution notes](docs/windows-package.md) before shipping a binary.
