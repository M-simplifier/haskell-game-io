# Drawing a procedural field

Use `WorldField` when a vertex shader can compute each copy of a mesh from
its index and the current frame's inputs. Create the mesh and material once.
Each frame passes the mesh handle, an instance count, textures and uniforms.
The renderer records one indexed draw for the field. It writes zero
per-instance records and reuses the mesh's vertex and index buffers.

`InstanceIndex` is a vertex-stage `Word32` expression. Every vertex in a copy
sees the same index, starting at zero for each draw. It also works with
`WorldInstances`, `WorldStream` and `WorldGenerate`. The index is independent
of the tag stored in an `InstanceData` record. [Vulkan InstanceIndex](https://docs.vulkan.org/refpages/latest/refpages/source/InstanceIndex.html)

For `RightShift` the host and device both return zero for counts of 32
or more. A dynamic shift uses the low five bits as a safe shift count and
selects zero for an out-of-range operand. `field-check` renders columns
0 through 64 to catch wraparound at word boundaries. `ModuloU` also
returns zero for a zero divisor.

## Animate rain with a seed and elapsed time

The mesh below is a single tapered streak in clip space. Its material
hashes the instance index with a seed. Three parts of the hash determine
horizontal position, fall phase and speed. Changing `elapsed` moves each streak
down the screen and wraps it back to the top. Supply a finite elapsed
time in seconds and an integer seed from 0 through 16,777,215 so the seed
is exactly representable in a float uniform.

```haskell
module Rain (withRain) where

import Control.Exception (bracket)
import GameIO.Graphics
import GameIO.Graphics.Shader

withRain :: Renderer -> Float -> ((Float -> WorldDraw) -> IO a) -> IO a
withRain renderer seed use = do
  count <- either (fail . show) pure (instanceCount 125000)
  slot <- maybe (fail "missing rain uniform slot") pure (uniformSlot 0)
  let streak x y = Vertex x y 0.4 0 0 (Color 1 1 1 1)
  shape <- either (fail . show) pure $
    meshData [streak (-0.001) 0, streak 0.001 0, streak 0.0018 0.018] [0, 1, 2]
  let paint = MaterialConfig WorldAdditive (rainVertex slot) (FragmentShader InterpolatedColor)
  bracket (createMesh renderer shape) (destroyMesh renderer) $ \mesh ->
    bracket (createMaterial renderer paint) (destroyMaterial renderer) $ \material ->
      use $ \elapsed ->
        WorldField mesh count material (ShaderInputs [] [Vec4 elapsed seed 0 0]) identityMat4

rainVertex :: UniformSlot -> VertexShader
rainVertex slot = SurfaceVertexShader $
  letVertex (mixBits (UnsignedBinary Xor InstanceIndex seed)) $ \entropy ->
    let initialX = fraction entropy 0 4095 4096
        phase = fraction entropy 12 2047 2048
        speed = 0.23 + 0.37 * fraction entropy 23 511 512
        x = 2 * initialX - 1 + 0.03 * sin (elapsed + 4 * phase)
        y = 2 * FloatUnary Float1 Fract (phase + elapsed * speed) - 1
        position = VertexPosition + MakeVec3 x y 0
        color = MakeVec4 0.48 0.72 1 0.11
    in VertexOutputs (Transform (Homogeneous position)) VertexUV color
         position VertexNormal VertexPosition VertexNormal VertexExtra
  where
    elapsed = Component X4 (Uniform slot)
    seed = SignedBits (Component Y4 (Uniform slot))
    shifted value n = UnsignedBinary RightShift value (UnsignedLiteral n)
    multiply value n = UnsignedBinary MultiplyU value (UnsignedLiteral n)
    mixBits value =
      let first = multiply (UnsignedBinary Xor value (shifted value 16)) 0x7feb352d
          second = multiply (UnsignedBinary Xor first (shifted first 15)) 0x846ca68b
      in UnsignedBinary Xor second (shifted second 16)
    fraction value shift mask divisor =
      UnsignedFloat (UnsignedBinary AndBits (shifted value shift) (UnsignedLiteral mask)) / divisor
```

Run the frame loop inside `withRain renderer 2718`. The callback receives
`rainAt`. Place `rainAt elapsed` in the frame's world draws behind any overlays.
Advance `elapsed` from your simulation or replay clock. For world-space rain,
build the streak positions in world coordinates and supply the camera's view
and projection matrix to `WorldField`.

`instanceCount` checks the range of the draw argument. Passing zero gives an
empty draw with zero texture reads. For a nonempty field the material and
sampled targets follow the same validation and lifetime rules as indexed
mesh draws. Field preparation costs depend on mesh and material bindings
and the supplied frame inputs. GPU work grows with the vertex and fragment
work of the copies.

Use `evaluateVertexInstance shader index` to evaluate a particular copy on
the host. Pass `Nothing` for the instance record with a field. Evaluation
through `evaluateVertex`, `evaluateVertexWith` or `evaluateVertexSampled`
uses index zero. An unsigned grid calculation can use
`UnsignedBinary ModuloU`, whose result is zero for a zero divisor.

## Verify and measure

Run the checker and shader validator on Windows x64 with a Vulkan adapter.

```powershell
cabal run field-check
cabal run field-check -- --bench
New-Item -ItemType Directory -Path .work -Force | Out-Null
cabal run field-check -- --spirv .work/field
Get-ChildItem .work -Filter field-*.spv | ForEach-Object {
  spirv-val --target-env vulkan1.3 $_.FullName
  if ($LASTEXITCODE -ne 0) { throw $_.Name }
}
```

The checker renders 131,072 independently seeded markers. Two times and two
seeds produce three pictures. Each 1024 × 512
RGBA8 picture matches a host pixel calculation and an equivalent
`WorldGenerate` draw byte for byte. It also checks the explicit evaluator
index, count bounds, modulo with a zero divisor, and the dependency on a sampled
render target. The indexed vertex, streaming vertex and fragment modules passed
SPIR-V validation for Vulkan 1.3. On Windows the full check passed the Khronos
validation layer with synchronization validation enabled. The rain example also
drew 125,000 streaks in one draw at 960 × 540 and changed between frames.
[Checker source](../test/FieldSpec.hs)

Measured on an RTX 3050 6 GB Laptop GPU with GHC 9.14.1 and `-O2`. Each case
prewarmed both slots and submitted 60 frames per run, with three runs. The
table gives the median of the run medians. Host bytes count the instance
records written per frame. The GPU column measures the offscreen work using
Vulkan timestamps. The two paths use different vertex input layouts and vertex
shaders while producing the same images in the checked fixture.

| Copies | Draw | Host instance bytes | CPU preparation (ms) | GPU (ms) |
| ---: | --- | ---: | ---: | ---: |
| 2,048 | `WorldField` | 0 | 0.0018 | 0.0108 |
| 2,048 | `WorldGenerate` | 81,920 | 0.0912 | 0.0149 |
| 131,072 | `WorldField` | 0 | 0.0025 | 0.1951 |
| 131,072 | `WorldGenerate` | 5,242,880 | 5.5962 | 0.5566 |

On the same machine, a direct GHC build of the checker with a fresh output
directory took 24.26 s. Rebuilding after a checker source edit took 2.44 s
with the library objects cached. Both builds used GHC 9.14.1 and `-O2`.
