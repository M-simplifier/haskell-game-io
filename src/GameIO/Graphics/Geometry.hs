-- | Host-side geometry. Describe surfaces in local coordinates, transform
-- the vertices, then perform one checked assembly before upload.
module GameIO.Graphics.Geometry
  ( plus, minus, times, dot, cross, norm, unit, between
  , rotateXMat4, rotateYMat4, rotateZMat4, point, direction
  , Patch, PatchError(..), grid, indexed, mapVertices, combine
  ) where

import Control.Monad (foldM)
import Data.List (mapAccumL)
import Data.Word (Word32)
import GameIO.Graphics.Plan

plus, minus, cross :: Vec3 -> Vec3 -> Vec3
plus (Vec3 a b c) (Vec3 x y z) = Vec3 (a+x) (b+y) (c+z)
minus p q = p `plus` times (-1) q
cross (Vec3 a b c) (Vec3 x y z) = Vec3 (b*z-c*y) (c*x-a*z) (a*y-b*x)

times :: Float -> Vec3 -> Vec3
times t (Vec3 x y z) = Vec3 (t*x) (t*y) (t*z)

dot :: Vec3 -> Vec3 -> Float
dot (Vec3 a b c) (Vec3 x y z) = a*x+b*y+c*z

-- | Rescale before squaring, including for tiny nonzero vectors.
norm :: Vec3 -> Float
norm v = case rescale v of
  (m,p) -> m * sqrt (dot p p)

-- | The zero vector stays zero. Inputs must be finite.
unit :: Vec3 -> Vec3
unit v = case rescale v of
  (0,_) -> Vec3 0 0 0
  (_,p) -> times (recip (sqrt (dot p p))) p

rescale :: Vec3 -> (Float,Vec3)
rescale v@(Vec3 x y z)
  | largest == 0 = (0,v)
  | otherwise = (largest, Vec3 (x/largest) (y/largest) (z/largest))
  where largest = max (abs x) (max (abs y) (abs z))

-- | Affine interpolation. The last argument may leave the unit interval.
between :: Vec3 -> Vec3 -> Float -> Vec3
between a b t = plus (times (1-t) a) (times t b)

-- | Right-handed rotations in radians, applied to column vectors.
rotateXMat4, rotateZMat4 :: Float -> Mat4
rotateXMat4 a = mat4FromColumns
  (Vec4 1 0 0 0) (Vec4 0 c s 0) (Vec4 0 (-s) c 0) (Vec4 0 0 0 1)
  where (s,c) = (sin a,cos a)
rotateZMat4 a = mat4FromColumns
  (Vec4 c s 0 0) (Vec4 (-s) c 0 0) (Vec4 0 0 1 0) (Vec4 0 0 0 1)
  where (s,c) = (sin a,cos a)

-- | Transform a position by an affine matrix, including translation.
-- For projection, use 'transformVec4' and divide by clip w explicitly.
point :: Mat4 -> Vec3 -> Vec3
point = transform 1

-- | Transform a displacement by an affine matrix. For surface normals,
-- nonuniform scaling requires the inverse transpose instead.
direction :: Mat4 -> Vec3 -> Vec3
direction = transform 0

transform :: Float -> Mat4 -> Vec3 -> Vec3
transform w m (Vec3 x y z) = case transformVec4 m (Vec4 x y z w) of
  Vec4 a b c _ -> Vec3 a b c

-- A patch is an unevaluated description. Counting precedes tessellation.
data Patch = Grid !Int !Int (Float -> Float -> Vertex)
           | Indexed !MeshData (Vertex -> Vertex)
data PatchError = InvalidGrid !Int !Int | InvalidMesh !PlanError
  deriving (Eq, Show)

-- | Sample an m by n grid of quads with (m+1)(n+1) vertices. UV runs
-- from 0 to 1 inclusive. Triangles wind in the direction of dv cross
-- du. Nonpositive subdivisions are rejected at 'combine'.
grid :: Int -> Int -> (Float -> Float -> Vertex) -> Patch
grid = Grid

-- | Include a checked, independently indexed mesh alongside the grids.
indexed :: MeshData -> Patch
indexed mesh = Indexed mesh id

mapVertices :: (Vertex -> Vertex) -> Patch -> Patch
mapVertices f (Grid m n sample) = Grid m n (\u v -> f (sample u v))
mapVertices f (Indexed mesh g) = Indexed mesh (f . g)

-- | Rebase indices once, preserving patch and triangle order. Check
-- vertex attributes against the same rules as a hand-authored mesh.
combine :: [Patch] -> Either PatchError MeshData
combine patches = do
  _ <- foldM measure (0,0) patches
  let (vertices,indices) = unzip (snd (mapAccumL append 0 patches))
  either (Left . InvalidMesh) Right (meshData (concat vertices) (concat indices))
  where
    bound = min (toInteger (maxBound :: Word32)) (toInteger (maxBound :: Int))
    measure _ (Grid m n _) | m <= 0 || n <= 0 = Left (InvalidGrid m n)
    measure (v,i) piece
      | v+m > bound || i+n > bound = Left (InvalidMesh MeshTooLarge)
      | otherwise = Right (v+m,i+n)
      where (m,n) = counts piece
    counts (Grid m n _) = ((mx+1)*(ny+1), 6*mx*ny)
      where mx = toInteger m
            ny = toInteger n
    counts (Indexed mesh _) =
      (toInteger (length (meshVertices mesh)), toInteger (meshIndexCount mesh))
    append offset (Indexed mesh f) =
      let vs = meshVertices mesh
      in (offset + fromIntegral (length vs), (map f vs, map (+offset) (meshIndices mesh)))
    append offset (Grid m n f) =
      (offset + fromIntegral ((m+1)*(n+1)), (vs,is))
      where
        vs = [ f (fromIntegral i / fromIntegral m) (fromIntegral j / fromIntegral n)
             | j <- [0..n], i <- [0..m] ]
        is = [ k | j <- [0..n-1], i <- [0..m-1]
                 , let a = offset + fromIntegral (j*(m+1)+i)
                       b = a+fromIntegral m+1
                 , k <- [a,b,a+1,b,b+1,a+1] ]
