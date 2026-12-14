# Follow a pixel through a picture

Run `cabal run ripple -- waves.png` on Windows x64 with a Vulkan 1.3 driver.
[The entire program](../examples/Ripple.hs) needs two shaders, a clock and
one intermediate image. Change either focus in `waves`. The ink in the second
pass follows both families of crests.

```haskell
ripple :: Screen Float -> Screen Texture -> (Int,Int) -> Float -> Picture LayerName
ripple field printInk size time = Picture
  [Layer Water RGBA16Float Full (pure (screen field size time))]
  (screen printInk size <$> colorOf Water)
```

The field has negative troughs and crests above one. An RGBA8 intermediate
would clip both. Run the field once into a floating-point target, then pass
its colour to the ink shader. The result goes to the window with `present`
or to a CPU image with `photograph`. Both take a compositor, the actual
canvas dimensions and the same `Picture`.

## What gets bound

`withScreen` creates a full-screen overlay material once. Its input type can
be a scalar, texture, tuple or your own record. Build the shader with
`sampler` and `parameter`. Each takes an ordinary record accessor. The
applicative expression assigns a slot to each accessor and feeds the matching
values into the material at draw time.

```haskell
data Grade = Grade { film :: Texture, exposure :: Vec4 }

grade :: Bindings Grade FragmentShader
grade = printFilm <$> sampler film <*> parameter exposure
  where
    printFilm image gain = FragmentShader $
      let linear = S.xyz (SampleAt image InterpolatedUV) * S.xyz (Uniform gain)
      in S.rgba (S.filmic linear ** (1/2.2)) 1
```

Use the imports in Ripple. A fifth sampler or 49th vector raises a
`BindingError` before material creation. Use each assigned slot as often as
needed. Manually chosen slots are the author's responsibility. `screenBatch`
covers the target with one triangle. For a pass that writes depth, use
`WorldDrawWith` and a world pipeline as in [Aperture](aperture.md).

## Plan before drawing

A `Recipe k Texture a` in [Graph](../src/GameIO/Graphics/Graph.hs) is a
function that works for every applicative interpreter of its texture reads.
In [Compositor](../src/native/GameIO/Graphics/Compositor.hs), `Recipe k a`
specializes the texture type. The planner interprets the reads as a set.
The executor interprets them as texture lookups. That is why the code that
requests a texture is also the dependency declaration.

Use `pure frame` for an independent pass. Combine reads with arbitrary
functions. The [demo](../examples/tidal/Tidal.hs) reads four attachments
at the opening.

```haskell
compose optics view actors foreground
  <$> colorOf Strait <*> depthOf Strait <*> colorOf Orrery <*> depthOf Orrery
```

Choose a different picture in Haskell to change the graph. Branch inside
a shader to change a pixel. A conditional inside a shader cannot remove a
declared texture read from the graph.

1. `planPicture Reuse size pic` checks positive dimensions and unique names.
   `Divide n` rounds up on both axes. `Fixed w h` makes an independent target.
2. Starting at the final output, traverse dependencies in ascending key
   order. Unused passes disappear. A missing live input identifies the reader.
   A cycle reports a path with the starting key repeated. Disconnected
   subgraphs are allowed to have unresolved references.
3. Mark the last reader of each value. A target is available to another
   pass starting **after** that reader. Reuse requires equal format, width
   and height. For this order and descriptor, allocating only when no target
   is free uses exactly the peak number of overlapping lifetimes.
4. `present` writes the last frame straight to the swapchain. `photograph`
   adds an RGBA8 output to the offscreen plan. `pictureSavings` counts logical
   colour and D32 bytes saved for that plan. It excludes image alignment,
   caches and driver allocation. A graph can save zero bytes.

This model draws on the [Filament FrameGraph](https://google.github.io/filament/notes/framegraph.html)
and [Unreal Render Dependency Graph](https://dev.epicgames.com/documentation/en-us/unreal-engine/render-dependency-graph-in-unreal-engine).
Game IO reuses whole targets on one graphics queue. It does not alias memory
between different Vulkan images, optimize the topological order for peak
storage, or insert synchronization for custom native commands.

## Keep the GPU busy

Create resources with `withOffscreenRenderer` or `withRenderer`, then
`withCompositor`. Keep all native calls on the owning Haskell thread.
Keep the meshes, materials and textures you supply alive across submissions.
The compositor owns the transient targets. At a constant resolution it
caches the current and preceding working sets. Resizing replaces the pool
after successful acquisition. `trim` drops cached targets. The renderer
retires their storage once queued uses complete.

* `rehearse` runs the graph through both frame slots. Warm each material
  combination that matters. A different swapchain format can still require
  another pipeline.
* `submitPicture` enqueues offscreen work and returns the serial.
  `submitPhotograph` returns a readback ticket. Drain finished reports
  regularly and bound the number of tickets your application keeps.
* `awaitReadback renderer ticket` returns top-left-first, tightly packed
  RGBA8 data. `presentReadback` captures the window path. A deferred frame
  may have no screenshot.
* Compare `withPolicy Distinct` against the default `Reuse` when diagnosing
  storage problems. `cabal test graph-laws` enumerates the 32,768 subsets of
  forward edges on six ordered vertices. `cabal run compositor-check` compares
  both plans on the GPU and checks late reads across resizes.

## Stop at a named attachment

```powershell
cabal run gameio -- inspect --at 10 --views chase --out layers
```

Open `layers/index.html`. The report associates each slot, lifetime and GPU
interval with the **original** rendering. For each diagnostic image the
viewer builds a separate picture ending at that layer. Reuse cannot erase
it in the middle of a read. Keep all producer inputs stable across these
replays. The technique is unsuitable for unrecorded, mutable external feeds.

The `Stored` probe displays RGBA8-range values directly. `Radiance` applies
a film curve for HDR viewing. `Proximity` exaggerates small changes in
projected depth. `Depth24` packs projected depth as a 24-bit number, high
byte in red. Decode the original PNG bytes with `unpackDepth24` before any
display conversion. This is quantized window depth. Recovering camera-space
distance also requires the original projection. Previews sample at the output
resolution, including when the underlying attachment has a different size.

For a complete example using both attachments in a subsequent pass, see
[contact shading, aerial perspective and shafts of light](relief.md).
