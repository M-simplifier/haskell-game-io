# Drawing, capturing and measuring frames

`GameIO.Graphics` can render to a window or run entirely without one. Use
`withRenderer window` when presentation is part of the job. For a test,
thumbnail, replay or batch of frames, `withOffscreenRenderer` opens a Vulkan
device without creating a window, surface or swapchain. Both paths use the
same material compiler, pass planner and drawing code.

## A complete windowless example

This program generates 4,096 colored squares from integer indices. It
warms the two frame slots, submits two snapshots of one target, checks a
pixel in the earlier snapshot and prints the two GPU intervals in nanoseconds.
The first ticket remains usable after the second submission overwrites the
target. Save the program as `Tiles.hs`.

```haskell
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import GameIO.Graphics
import GameIO.Graphics.Shader

main :: IO ()
main = withOffscreenRenderer $ \r ->
  bracket (createRenderTarget r RGBA8 512 512) (destroyRenderTarget r) $ \image ->
  bracket (createInstanceTemplate r square) (destroyInstanceTemplate r) $ \shape ->
  bracket (createMaterial r material) (destroyMaterial r) $ \paint -> do
    let passes n =
          let draw = WorldGenerate shape 4096 (tile n) paint (ShaderInputs [] []) identityMat4
          in [RenderPass image (Frame (Color 0 0 0 1) [draw] [])]
    _ <- prewarmOffscreen r (passes 0)
    _ <- drainReports r
    first <- submitOffscreenReadback r (passes 1) image
    second <- submitOffscreenReadback r (passes 2) image
    frame <- awaitReadback r first
    _ <- awaitReadback r second
    let rgba = BS.take 4 (BS.drop (4 * (4 * pixelWidth frame + 4)) (pixelRGBA8 frame))
    unless (rgba == BS.pack [25,90,185,255]) (fail "unexpected first tile")
    reports <- drainReports r
    print (rendererAdapterName r, map (frameGPUNSec . reportMetrics) reports)

square :: [Vec3]
square = [Vec3 x y 0 | (x,y) <- [(-s,-s),(s,-s),(s,s),(-s,-s),(s,s),(-s,s)]]
  where s = 0.010

material :: MaterialConfig
material = MaterialConfig WorldDepth vertex (FragmentShader InterpolatedColor)
  where
    root = MakeVec3 (Component X4 InstanceRoot) (Component Y4 InstanceRoot)
             (Component Z4 InstanceRoot)
    vertex = VertexShader (Transform (Homogeneous (FloatBinary Float3 AddF VertexPosition root)))
               (MakeVec2 0 0) InstanceColor

{-# INLINE tile #-}
tile :: Int -> Int -> InstanceData
tile n i =
  InstanceData (Vec4 (center col + dx) (center row) 0.5 1) (Vec4 dx 0 0 1)
    (fromIntegral (25 + col*2), fromIntegral (90 + row), 185, 255) (fromIntegral i)
  where
    (row,col) = i `quotRem` 64
    center x = (fromIntegral x + 0.5) / 32 - 1
    dx = fromIntegral (n `rem` 16) / 4096
```

From the repository root on Windows x64, with the package dependencies
available to GHC, run the following commands. A normal Cabal application can
instead depend on `haskell-game-io:graphics`, `haskell-game-io:core` and
`bytestring`.

```powershell
New-Item -ItemType Directory -Path .work -Force | Out-Null
ghc -O2 -threaded -XGHC2021 -isrc -isrc/native -outputdir .work/tiles Tiles.hs -lgdi32 -luser32 -lkernel32 -o .work/tiles.exe
& .work/tiles.exe
```

Use `WorldInstances` with `createInstances` for geometry that stays on the
device across frames. Choose `WorldStream` when the simulation already
produces a list. Choose `WorldGenerate` when a record can be calculated
from its index. With optimization enabled, an inlinable producer such as
`tile` lets GHC fuse generation, validation and writes to mapped memory.
A large or opaque producer may still allocate intermediate records. Both
dynamic forms share slot-local buffers across draws and passes. Zero
instances produce no draw. Negative counts, counts exceeding 32 bits and
non-finite record vectors raise `InvalidInstances` before submission.

`WorldDepth` tests depth with `LESS`. `WorldDepthLessOrEqual` also accepts
a fragment at the current depth and writes its depth. This lets a full-screen
composition preserve a valid far-plane value of one against a clear depth
of one. Both modes use world geometry.

### Replay a list from the light

Choose the objects that cast a shadow. Exclude a sky dome or a sea surface
if it should never cast one. Rebuild the transforms and any per-view
uniforms for the light. Given the resulting list of valid `WorldDraw` values,
import `Data.Maybe (mapMaybe)` and use either of these operations.

```haskell
-- Preserve the colour program on every depth-writing draw.
opaque = filter worldWritesDepth lightView

-- Produce depth and keep the colour attachment at its clear value.
shadow = Frame (Color 0 0 0 1) (mapMaybe shadowCaster lightView) []
```

The predicate tests pipeline state and explicit empty draws. It does not
inspect the resulting pixels. A fragment shader writing depth one is still a
depth writer. Both operations omit `WorldAlpha` and `WorldAdditive`.

`shadowCaster` keeps the original vertex program, discard condition, explicit
depth, comparison and custom bindings. A texture used by a cutout or a
displacement still has to be available. An ordinary textured mesh can omit
its colour texture. The result borrows the original resources. Keep them
alive through submission and release the original handles when finished.
The renderer defers destruction through GPU completion. Every later
submission needs the original resources to be alive. The renderer caches
the alternate pipeline on first use. Rehearse the shadow view too if that
first frame matters.

This is a colour-write mask and a cheaper fragment program. The render target
still has a colour attachment and still clears it. Read the shadow via
`depthOf`. Screen-space shading, changing uniforms and geometry that faces
the camera must still be adapted to the light by the caller.

### Compare depth and cost

`cabal run shadow-check -- --bench` first compares the two D32 textures
on the GPU for exact sample equality, checks all four channels of the
shadow clear colour, and verifies that the normal material still writes
colour. It then alternates the three paths over 45 warmed, offscreen
1024 × 1024 rehearsals per path on each of two synthetic scenes. The
timing covers a prepared list and excludes application-side list creation.

On a GeForce RTX 3050 6GB Laptop GPU, three runs with GHC 9.14.1 gave
the following ranges of per-run GPU medians in milliseconds.

| Scene | All draws | Filter | Depth replay |
| --- | ---: | ---: | ---: |
| Colour-heavy procedural surfaces, a cutout, a veil and 4096 additive quads | 0.399–0.520 | 0.224–0.294 | 0.043–0.056 |
| 400 individual opaque tiles | 0.036–0.039 | 0.036–0.039 | 0.019–0.022 |

The first case drops from 8200 to 6 triangles before simplifying the
remaining materials. The second retains all 800 triangles. There, CPU
preparation rose from 0.011–0.012 to 0.015–0.016 ms. Measure the actual
shadow pass before adopting this for a scene dominated by cheap geometry.
These figures describe one pass on one adapter, with other processes active.

## Deciding when to wait

| Operation | What the caller gets |
| --- | --- |
| `submitOffscreen r passes` | A submission number. The GPU may still be working. |
| `renderOffscreen r passes` | A completed batch. An empty list is a no-op. |
| `prewarmOffscreen r passes` | The second completed report after actually running the passes twice, once per slot. Both sets of writes commit. |
| `submitOffscreenReadback r passes image` | A durable ticket for the last color version of `image` in this batch. |
| `pollReadback r ticket` | `Nothing` while pending, otherwise the captured pixels. A ready poll can perform CPU copies. |
| `awaitReadback r ticket` | Pixels after completing work through the ticket's submission. |
| `renderOffscreenReadback r passes image` | A synchronous capture. Use `[]` to copy an already written target. |
| `waitRenderer r` | Completion of all outstanding graphics submissions, including their capture copies and timestamp collection. |

Prewarm representative inputs for **each** material, target format and
vertex layout that the scene will use. Prewarming an offscreen pass does
not acquire a window image or exercise unvisited pipeline variants. Use
dedicated warm-up targets for feedback or accumulated history. For
presentation, `renderFrame` and `renderPasses` queue ordinary frames.
Their readback variants wait for a copy from the surface image. Calling
a presentation operation on a windowless renderer raises
`NoPresentationSurface`.

Submit the next capture before awaiting the previous ticket to overlap CPU
work with GPU execution. Keep a short queue and consume the last ticket at
the end. Awaiting a newer ticket first also completes earlier tickets. A
recycled slot copies outstanding pixels to an immutable `ByteString`, so
holding many tickets retains many frames of **CPU** memory. Retrieve pixels
inside the renderer scope. The copied bytes can be processed anywhere.

`FramePixels` has one tightly packed RGBA8 pixel per four bytes, with the
top row first and the actual target extent. BGRA presentation surfaces are
swizzled. RGBA8 targets preserve the bytes stored by the device, including
its UNORM rounding at half steps. An RGBA16Float capture clamps each channel
to [0,1], maps NaNs to zero and rounds to nearest with ties to even. The
copy applies no tone mapping, gamma curve, vertical flip or alpha conversion.
Render a display transform into an RGBA8 target first if the source is HDR.

## Ownership and synchronization

Keep native operations on the owning thread. Each windowless renderer has
its own device and Haskell owner thread. Independent renderers may run
concurrently. A resource or ticket from another renderer raises
`ForeignResource`. Destroying a resource invalidates its handle immediately.
Physical destruction waits for the last graphics submission that could
reference it. Uploaded meshes, textures and static instance buffers still
use synchronous staging uploads. Repeatedly uploading and destroying them
in the draw loop has a measurable cost.

Two frame slots own command buffers, acquisition and draw fences, timestamp
pools, and growable mapped regions for overlays, instance streams, uniforms
and pixel copies. Window depth attachments also follow the slots. The
next submission waits only when its slot needs recycling. Validation
failure, minimization and acquisition timeout consume no submission number.
An unrecoverable recording or submission failure faults the renderer. If
completion cannot be established during cleanup, the cleanup gate retains
the relevant native resources.

A successful submission makes its target versions available to the
planner immediately. Image barriers order attachment writes, shader reads,
transfer reads and later overwrites on one graphics queue. Copying returns
the image to sampled layout. A transfer-to-host buffer barrier and a
completed fence precede CPU reads from coherent mapped memory. A later
graphics fence also covers prior commands on this queue, which permits
deferred release. These decisions follow the Vulkan
[synchronization rules](https://docs.vulkan.org/spec/latest/chapters/synchronization.html)
and [queue submission contract](https://docs.vulkan.org/refpages/latest/refpages/source/vkQueueSubmit.html).

Presentation has a separate completion condition. Each swapchain image owns
its presentation semaphore and maintenance fence. Recreating the swapchain
drains graphics work and waits for pending presentation fences before
releasing that generation. See the
[Khronos semaphore reuse guide](https://docs.vulkan.org/guide/latest/swapchain_semaphore_reuse.html).
Windowless execution skips the window-system extensions and their dispatch
tables. It still requires Vulkan 1.3, a graphics queue, dynamic rendering,
D32, at least five bound descriptor sets and support for the target formats
and memory types used by the scene.

## Reading a report

`rendererLastSubmission` starts at zero and counts successful window and
offscreen submissions. Match `readbackSubmission` to `frameSubmissionIndex`
in `reportMetrics`. `rendererLastReport` and `rendererLastMetrics` return
the most recently **collected** submission. `drainReports` checks signaled
fences without waiting and consumes up to the newest 512 unread reports in
order. A sequence gap exposes an overrun. Drain regularly, then call
`waitRenderer` followed by `drainReports` to include the final frames.

* `framePrepareNSec` covers planning, resolving materials and packing.
  `frameFenceWaitNSec` covers waiting to reuse the slot.
  `reportAcquireNSec` includes image acquisition and the wait for that
  image's previous presentation. It is zero offscreen.
* `frameEncodeNSec`, `frameSubmitNSec` and `framePresentCallNSec` are host
  intervals. `reportSubmittedAtNSec` and `reportCompletedAtNSec` use
  `GHC.Clock.getMonotonicTimeNSec`. The latter records when the host
  observed completion, which can be much later than GPU completion.
  `reportReadbackNSec` measures CPU copy and conversion after that observation.
  File encoding, storage and the time a monitor displays a frame are outside
  these measurements.
* `frameGPUNSec` spans the commands, including any capture transfer.
  `reportPasses` follows encoding order with a final window pass when
  presenting. It records physical draw calls after clipping and batching,
  dynamic stream draws, instance and triangle counts, and extent. Per-pass
  GPU intervals may overlap. Do not add them to estimate total GPU time.
  Missing timestamps are `Nothing`. Modular counter arithmetic assumes
  each interval is shorter than one counter period. See
  [timestamp writes](https://docs.vulkan.org/refpages/latest/refpages/source/vkCmdWriteTimestamp.html)
  and [query availability](https://docs.vulkan.org/refpages/latest/refpages/source/vkGetQueryPoolResults.html).

## Reproduce the measurements

```powershell
cabal run renderer-check
cabal run renderer-bench -O2 -- --verify --frames 200 --warmup 24 --jobs 1 --mode submit +RTS -N1 -T -RTS
cabal run renderer-bench -O2 -- --frames 200 --warmup 24 --jobs 1 --mode sync +RTS -N1 -T -RTS
```

[The benchmark](../bench/Renderer.hs) renders offscreen on a hidden window
for compatibility with the [baseline source](https://github.com/M-simplifier/haskell-game-io/tree/c50ea36870af7300f6f4b004b9601a5fcff35d1d).
To compare the same harness against that source, place the old checkout
at `.work/baseline` and compile the legacy branch separately.

```powershell
ghc -O2 -threaded -rtsopts -XGHC2021 -DRENDERER_BENCH_LEGACY '-i.work/baseline/src' '-i.work/baseline/src/native' -outputdir .work/legacy bench/Renderer.hs -lgdi32 -luser32 -lkernel32 -o .work/legacy.exe
& .work/legacy.exe --frames 200 --warmup 24 --jobs 1 +RTS -N1 -T -RTS
```

Windows x64, NVIDIA GeForce RTX 3050 6GB Laptop GPU, GHC 9.14.1,
`-O2 -threaded` and `+RTS -N1 -T`. Each workload used a 512×512 target,
one renderer, 24 warm-up frames and 200 measured frames. Five runs
alternated the order of the baseline and current builds. The table gives
the median **total wall time in milliseconds for 200 completed frames**,
including the final GPU wait. Audio, presentation, validation layers,
pixel verification and file output were outside the timed region.

| Workload | Baseline synchronous | Current synchronous | Current two slots |
| --- | ---: | ---: | ---: |
| Recreate 4,096 resident instances per frame | 281.564 | 283.538 | 305.706 |
| Same dynamic values via `WorldStream` | — | 91.394 | 67.814 |
| Same dynamic values via `WorldGenerate` | — | 41.920 | 23.516 |
| Reuse 4,096 static instances | 27.515 | 25.205 | 12.476 |
| 2,048 adjacent overlay quads | 139.181 | 117.534 | 79.907 |
| Two passes, sampling the first image | 26.737 | 31.422 | 14.484 |

The generated case changed **both** how records reach the GPU and how
frames overlap. In this workload the two-slot generated path took
21.808–31.574 ms across runs, compared with 246.911–295.929 ms for the old
recreate-every-frame path. Their median host call p50/p95 values were
0.101/0.176 ms and 1.318/2.068 ms respectively. GHC allocation fell from
about 1,056,045 to 29,538 bytes per frame. These counters exclude driver
and device allocations. The generated path's GPU interval p50/p95 was
0.025/0.027 ms. The baseline had no offscreen GPU counter. Recreating
resident buffers remained expensive, and the synchronous two-pass test
got slower. A game with different shader, geometry or pacing costs needs
its own measurement.

`--verify` compares the complete resident, streamed and generated images
at frame 3 and checks an independently expected pixel. The
[renderer checks](../tests/GraphicsRenderer.hs) also exercise true
windowless concurrency, resource rejection, odd-sized captures, ticket
retention after overwrites, bounded reports and hidden swapchain resizing.
On this adapter the renderer checks, graphics smoke test and a short
benchmark verification run passed with Khronos validation 1.4.363,
including synchronization and object lifetime checks. These observations
cover the tested workloads and device.
