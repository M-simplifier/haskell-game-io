# The flight through the opening

At 10 seconds the pilot crosses into a different world. The camera is still
over the sea. A stall here spoils the shot even if the other 19 seconds
are fast. This test retains the individual frames, including the slowest one.

[Download the frame data](tidal-glass.csv) · [Dynamic geometry comparison](renderer.md) · [Visibility tests](visibility.md)

For the follow-up, see [diagnosing late frames](frame-pacing.md) and the
[eleven-pass station sequence](last-platform.md#frame-times).

## Run the experiment

From a Windows x64 checkout, use a fresh directory for each result.

```powershell
cabal build exe:gameio
$g = cabal list-bin exe:gameio
$cross = @('bench', '--at', '9', '--frames', '121', '--fps', '60')
& $g @cross --lockstep --cold --out cold
& $g @cross --lockstep --out fine
& $g @cross --lockstep --sampling native --out native
& $g @cross --lockstep --size 1920x1080 --sampling native --out hd
& $g @cross --lockstep --size 1920x1080 --out hd-fine
& $g @cross --out queue
& $g bench --at 0 --frames 1200 --fps 60 --lockstep --out all
```

These runs used GHC 9.14.1, the default Cabal build profile with the studio
executable at `-O2 -threaded -N2`, Windows x64, an i7-13620H and an NVIDIA
GeForce RTX 3050 6GB Laptop GPU. One run per row, in this order. There was
no display surface, validation layer, sound output, image readback or PNG
encoding. The seven passes include the reflected world, sea, sky mechanism,
depth composite, bloom and display conversion. The fine 800×450 shot renders
its main views at 1600×900. Fine 1920×1080 uses 2880×1620. Native uses the
output extent for the main views.

## Where the time went

Columns through **Max** measure milliseconds from the CPU entering the frame
job to observing a signalled fence. **Over** counts observations longer than
1/60 second. **GPU p99** uses the device timestamps in milliseconds.
Percentiles use the nearest rank. Each of the first five rows samples both
ends of 9–11 seconds. The last row spans 0 up to, but excluding, 20 seconds.

| Run | Frames | Median | p95 | p99 | Max | Over | GPU p99 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| cold | 121 | 2.231 | 2.781 | 4.754 | 398.996 | 1 | 3.715 |
| fine | 121 | 2.072 | 2.712 | 2.872 | 2.879 | 0 | 1.624 |
| native | 121 | 1.115 | 1.580 | 2.105 | 2.551 | 0 | 0.644 |
| hd | 121 | 2.722 | 3.465 | 3.874 | 3.935 | 0 | 2.404 |
| hd-fine | 121 | 4.888 | 5.625 | 6.014 | 7.104 | 0 | 4.945 |
| all | 1200 | 2.003 | 2.713 | 3.120 | 18.516 | 1 | 2.135 |

* **First use.** The cold process skipped rehearsal. Its first CPU preparation
  took 333.46 ms. Its GPU interval was 1.78 ms. The fine process spent
  466.81 ms on loading and 38.46 ms rehearsing at 0, 5, 10 and 15 seconds,
  then observed its first frame in 2.25 ms. Setup is outside the table. The
  driver cache was left alone. These separate processes do not establish
  how much cold compilation cost was moved or avoided.
* **Long tail.** In the full take, frame 956 spent 16.90 ms in host encoding
  and 1.22 ms on the GPU. These measurements do not isolate scheduling,
  garbage collection and driver work inside that host interval.
* **Overlap.** The `queue` run reused two slots without a per-frame wait.
  It finished 611.3 jobs per second versus 480.9 in `fine`. The p99 time to
  observe a fence rose to 7.73 ms. Later polling can move that observation.
  The CSV includes this run separately.

The input movie uses 120 ticks per second. `--fps` selects sample times.
The benchmark issues work as fast as the selected wait policy allows.
Display refresh, input delay, scanout and the cost of a live audio stream
require other measurements. The [studio guide](studio.md) describes
presentation logs and capture modes. The [renderer guide](renderer.md)
reports a separate workload with thousands of moving instances.

## Rebuilding from source

In a fresh extraction of the Cabal source distribution on the same laptop,
the command below took 50.61 s, then 0.71 s with no changes. Editing the
time argument in Ripple and repeating the build took 3.43 s. This was one
wall-clock observation per build with dependencies already installed.
An empty build directory was used for the first run. A local Cabal project
containing `packages: .` isolated the extraction from the parent checkout.

```powershell
cabal build --offline -j4 exe:gameio exe:ripple lib:haskell-game-io exe:gameio-audio-worker --builddir=b
```
