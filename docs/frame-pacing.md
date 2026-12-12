# Diagnosing slow Tidal Glass frames

`frame-pacing` draws the unedited 20-second Tidal Glass take at 60 sample
times per second. It waits for each of the 1,200 submissions to finish
before starting the next. The 800×450 output uses the same seven passes and
1600×900 main views as the [original lockstep benchmark](performance.md).
The scene runs offscreen with no audio, readback, or pacing delay.

## Record a take on Windows x64

```powershell
cabal build --enable-optimization=2 exe:frame-pacing
$p = cabal list-bin --enable-optimization=2 exe:frame-pacing
& $p +RTS -T -s -N2 -RTS > default.csv
& $p +RTS -T -s -N2 -A16m -RTS > larger.csv
& $p --extra-rehearsal +RTS -T -s -N2 -RTS > rehearse.csv
```

The first four rehearsals exercise both Vulkan slots at 0, 5, 10, and 15
seconds. `--extra-rehearsal` repeats the 15-second rehearsal, adding two
pre-measurement submissions without changing the take. Use `--frames N` to
sample its first `N` frames. The benchmark buffers rows and prints them after
rendering. Its totals can differ from the studio runner, which also assembles
the capture and per-pass reports.

The CSV gives a zero-based sample number, a renderer submission serial, and
host intervals in nanoseconds. The interval from entering the compositor to
observing completion is `submit_ns + wait_ns`. Within `submit_ns`, the renderer
times preparation, command encoding, and the fence reset and Vulkan queue
submission. Within `wait_ns`, it waits for the fence and collects the report.
`gpu_ns` comes from Vulkan timestamps and can overlap either host interval.
An empty value means the timestamps were unavailable.

The `*_alloc_bytes` columns measure allocation charged to the rendering
Haskell thread. The `*_gcs`, `*_major_gcs`, and `*_gc_ns` columns measure changes
in the process-wide GHC counters at the phase boundaries. Counter reads take
time. GC close to a boundary can be assigned to a neighboring phase. The
`*_thread_cycles` columns report CPU cycles charged to the render thread,
including work in the driver on that thread. Keep cycles in their original
unit. Native allocations are outside the Haskell counters. The benchmark
prints aggregate process CPU time for the frame loop to standard error.
The optional `-s` summary covers the whole process, including setup and CSV
output. [GHC allocation counter](https://downloads.haskell.org/ghc/9.14.1/docs/libraries/base-4.22.0.0-66f8/GHC-Conc.html#v:getAllocationCounter) ·
[GHC runtime statistics](https://downloads.haskell.org/ghc/9.14.1/docs/libraries/base-4.22.0.0-66f8/GHC-Stats.html) ·
[Windows thread cycle counter](https://learn.microsoft.com/en-us/windows/win32/api/realtimeapiset/nf-realtimeapiset-querythreadcycletime)

Sort the runs by the interval of interest, then inspect how the other columns
changed on those same frames.

```powershell
Import-Csv default.csv | Sort-Object { [long]$_.vk_submit_ns } -Descending |
  Select-Object -First 5 frame,serial,submit_ns,vk_submit_ns,wait_ns,gpu_ns,submit_gcs
```

For a follow-up run, `--trace` writes `submit`, `wait`, and `complete` markers
with the corresponding frame number. This command logs user markers and GC
events. Use `ghc-events show frame-pacing.eventlog` to inspect them and keep
the trace run separate from the timing comparison. [GHC event logging](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/runtime_control.html#rts-flag--l)

```powershell
& $p --trace +RTS -T -l-agu '-olframe-pacing.eventlog' -RTS > trace.csv
```

## The encode spike and the repeated submission spike

The earlier take recorded 16.90 ms of command encoding and 1.22 ms on the
GPU at frame 956. In three new runs at `-N2`, that frame took 0.116–0.150 ms
to encode and 1.168–1.201 ms on the GPU. All 3,600 frames completed within
16.67 ms. The earlier spike remains unexplained. [Earlier observations](performance.md)

Another spike follows the submission serial. In an alternating comparison,
the longest Vulkan submission interval occurred at serial 998 in all three
standard runs, at frame 989. The two extra rehearsal submissions moved it to
frame 987 in all three runs, still at serial 998. The interval was
1.341–2.185 ms across the six runs and every affected submission had zero
GC collections. The interval covers reset and queue submission, so this
experiment locates the spike by submission number and leaves the underlying
driver or OS behavior open.

## GC frequency and late frames

These results used GHC 9.14.1 with all modules built at `-O2`, Windows x64,
an Intel Core i7-13620H, and an NVIDIA GeForce RTX 3050 6GB Laptop GPU.
There were three runs per policy, interleaved in changing order on a shared
machine. Ranges are the low and high across runs. p99 uses nearest rank for
each run. RTS peak memory is from `-s`. GC counters here cover the measured
frames and omit rehearsal and output.

| RTS policy | p99 to completion (ms) | Slowest frame (ms) | Collections (major) | Largest frame GC time (ms) | RTS peak (MiB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| `-N2`, defaults | 2.868–2.924 | 3.433–3.539 | 109 (0) | 0.413–0.599 | 94 |
| `-N2 -A16m` | 3.355–3.562 | 5.760–7.038 | 16 (2) | 3.571–4.950 | 115 |
| `-N1`, defaults | 2.837–2.998 | 3.419–4.799 | 109 (0) | 0.612–0.712 | 84 |
| `-N1 -A16m` | 2.931–3.095 | 3.233–3.880 | 27 (0) | 1.345–1.884 | 96 |

`-N2 -A16m` cut GC frequency and made the late frames longer. In its
slowest frame, the host took 5.451 ms to submit with 4.950 ms of GC and
the GPU took 1.525 ms. A separate forced major collection after rehearsal
also moved later collections into the take. At `-N2` the worst frame rose
from 3.758–4.078 ms to 5.095–5.274 ms in that comparison. The studio keeps
its existing RTS defaults. These timings describe rendering and completion
on one machine. Window refresh, input, sound, and long sessions need their
own measurements. [GHC GC and scheduling options](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/runtime_control.html#rts-options-to-control-the-garbage-collector)

An experiment in the renderer packed the image barrier directly into its
Win64 layout, preserving the calls and their stage masks. This reduced median
submit allocation from 373,248 to 321,504 bytes per frame (13.9%) over three
paired runs. p99 ranged from 2.800 to 3.119 ms, versus 2.903 to 3.016 ms in the
paired controls. One run had 5.886 ms of GC in a 7.797 ms frame. The result
identifies a source of allocation to revisit with sustained runs. The two
packing paths produced identical barrier bytes in 294 cases covering all
image usage transitions with representative handles and aspect masks. The
release keeps the generic image barrier packing path.
