{-# LANGUAGE RankNTypes #-}

-- | Compose two views through a planar opening while retaining screen depth.
module GameIO.Graphics.Aperture
  ( portalIntersection
  , perspectiveDepth
  , linearDepth, reciprocalDepth
  , depthComposite
  ) where

import GameIO.Graphics.Plan (Vec3, Vec4)
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface (F, branch, choose, dot, maxE, minE, w, x, xyz)

-- | Signed ray parameter at @dot normal position + offset = 0@. For a ray
-- starting at the camera, scale its direction so that its dot product with
-- the camera's unit forward vector is one. The result is then view depth in
-- world units. Either orientation of the plane is accepted. Parallel rays
-- and zero plane normals yield @-1@. Hits behind the camera have nonpositive
-- depth. Keep native shader inputs and intermediates in finite Float range.
-- The reference evaluator also maps nonfinite intersections to @-1@.
portalIntersection :: F l Vec3 -> F l Vec3 -> F l Vec4 -> F l Float
portalIntersection origin direction plane = letExpr plane $ \equation ->
  let normal = xyz equation
  in letExpr (dot normal direction) $ \denominator ->
    branch (Compare Greater (abs denominator) 0 `andF` finite denominator)
      (letExpr (-(dot normal origin + w equation) / denominator) $ \distance ->
        choose (finite distance) distance (-1))
      (-1)

-- | Project a positive view depth with the same near and far distances as
-- 'GameIO.Graphics.Plan.perspectiveMat4'. An opening before the near plane
-- projects to zero and may still reveal the other view. A nonpositive hit,
-- a hit on or beyond the far plane, or nonpositive or reversed clip ranges
-- yield one, which closes the opening. Visible hits stay strictly below one
-- even when their projected depths would round up to it.
perspectiveDepth :: F l Float -> F l Float -> F l Float -> F l Float
perspectiveDepth near far distance = letExpr near $ \n -> letExpr far $ \f ->
  letExpr distance $ \d ->
    let validProjection = Compare Greater n 0 `andF` Compare Less n f `andF` finite f
        forwardHit = Compare Greater d 0 `andF` Compare Less d f
    in branch (validProjection `andF` forwardHit)
      (letExpr (maxE n d) $ \z ->
        -- Taking the differences first preserves precision close to either
        -- clip plane and avoids forming the potentially huge product z * f.
        minE (FloatLiteral (1 - encodeFloat 1 (-24))) (((z - n) / z) / ((f - n) / f)))
      1

-- | Recover positive eye-space distance along the camera's forward axis
-- from a perspective depth attachment. A cleared pixel (depth one) maps
-- to the far plane. Invalid clip ranges and nonfinite samples yield zero.
-- Finite samples outside the viewport interval saturate to the endpoints.
linearDepth :: F l Float -> F l Float -> F l Float -> F l Float
linearDepth = unproject $ \n f z ->
  branch (Compare Less z 1) (minE f (n / ((1-z) + z*(n/f)))) f

-- | Inverse eye-space distance for defocus and other lens effects. Keep
-- both reciprocals representable as Float. Interpolate from both ends
-- to preserve the far endpoint even when far is much larger than near.
reciprocalDepth :: F l Float -> F l Float -> F l Float -> F l Float
reciprocalDepth = unproject $ \n f z -> (1-z)/n + z/f

unproject :: (F l Float -> F l Float -> F l Float -> F l Float)
          -> F l Float -> F l Float -> F l Float -> F l Float
unproject formula near far sample =
  letExpr near $ \n -> letExpr far $ \f -> letExpr sample $ \z ->
    let valid = Compare Greater n 0 `andF` Compare Less n f `andF` finite f `andF` finite z
    in branch valid (formula n f (maxE 0 (minE 1 z))) 0

-- | Bind current color, current depth, other color, and other depth to slots
-- 0 through 3, respectively. The views share the same camera and viewport.
-- Depth samples use nearest filtering and store window depth in red, with
-- zero nearest and one farthest. The depth at the opening must lie in
-- @[0,1)@ and the interior expression must be strictly positive. Both views
-- must be at or behind the opening there. The color transform applies to the
-- other view, and the selected view supplies both color and depth.
depthComposite :: (forall l. F l Float) -> (forall l. F l Float)
               -> (forall l. F l Vec4 -> F l Vec4) -> FragmentShader
depthComposite planeDepth interior transformOther = DepthFragmentShader depth color
  where
    depth :: F l Float
    depth = letExpr (depthAt Texture1) $ \current -> letExpr (depthAt Texture3) $ \other ->
      choose (through current other) other current

    color :: F l Vec4
    color = choose (through (depthAt Texture1) (depthAt Texture3))
      (transformOther (textureAt Texture2)) (textureAt Texture0)

    through :: F l Float -> F l Float -> F l Bool
    through current other = letExpr planeDepth $ \plane ->
      Compare Greater interior 0
        `andF` Compare LessEqual 0 plane
        `andF` Compare Less plane 1
        `andF` Compare LessEqual plane current
        `andF` Compare LessEqual plane other

    depthAt slot = x (textureAt slot)
    textureAt slot = SampleAt slot InterpolatedUV

andF :: F l Bool -> F l Bool -> F l Bool
andF = BoolBinary Both

finite :: F l Float -> F l Bool
finite a = Compare LessEqual (abs a) (FloatLiteral (encodeFloat 16777215 104))
