# Making a mesh from surfaces

A sleeve, a nose and a lock of hair can all start as functions of two
coordinates. A `Patch` keeps the function until the patches for a mesh
are ready. Pick a resolution for each piece, pass them together to
`combine`, then upload one mesh. The assembly has no renderer dependency.

```haskell
import GameIO.Graphics.Geometry
import GameIO.Graphics.Plan

ribbon :: Vec3 -> Patch
ribbon origin = grid 48 3 $ \u v ->
  let local = Vec3 (1.2*u) (0.12*sin (9*u) + 0.09*v) 0
      dye = Color 0.78 0.05 0.01 1
  in VertexWithDetails (plus origin local) (Vec2 u v) dye
       (Vec3 0 0 (-1)) (Vec2 (u*u) 0)

scarf :: Either PatchError MeshData
scarf = combine [ribbon (Vec3 0 0 0), ribbon (Vec3 0 0.14 0.02)]
```

Here the last two components can drive a vertex shader. A point at
the free end moves further than one at the knot. See the
[traveller's clothes](../examples/station/Actor/Costume.hs) and the
[vertex shader](../examples/station/Actor.hs) for the animated version.

A grid with `m` by `n` cells samples both ends of each interval. It
produces `(m+1)*(n+1)` vertices and `6*m*n` indices. Triangles face
in the direction of the cross product of the tangent along v with the
tangent along u. Closed surfaces can supply different texture coordinates
on the two sides of the seam. For arbitrary topology, add pre-indexed
geometry with `indexed`. Apply `mapVertices` to a patch to edit any of
its attributes before validation.

`combine` checks the dimensions and total counts in unbounded integers
before evaluating the grids, then rebases all indices and validates
the result with `meshData`. These bounds concern representability.
A legal mesh can still exceed the available memory.

## Points, directions and normals

`point m` includes the translation of an affine matrix. `direction m`
omits it. Both assume the matrix has an affine bottom row. For a
projective camera use `transformVec4` and keep the fourth coordinate.
For normals under nonuniform scaling, use the inverse transpose of
the linear part or recompute the normal from the two transformed tangents.

`rotateXMat4`, `rotateYMat4` and `rotateZMat4` take radians. With column
vectors a product `multiplyMat4 a b` applies b first. The first grid in
the example lies in the xy plane and its geometric normal points toward
negative z. Rotating it about x by π/2 makes the normal face positive y.

Run `cabal test geometry-laws` for transformation identities, winding,
reindexing, invalid attributes, dimension overflow and tessellation checks.
