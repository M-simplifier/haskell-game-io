module GameIO.Motion.Transform
  ( Rotation
  , RotationError(..)
  , identityRotation
  , quaternionRotation
  , rotationQuaternion
  , axisAngle
  , rotationX
  , rotationY
  , rotationZ
  , composeRotation
  , interpolateRotation
  , Transform(..)
  , identityTransform
  , interpolateTransform
  , transformMatrix
  , Affine(..)
  , affineMatrix
  , transformAffine
  , inverseBindAffine
  , composeAffine
  , finiteAffine
  , finite
  ) where

import GameIO.Graphics.Plan (Mat4, Vec3(..), Vec4(..), mat4FromColumns)
import GHC.Float (double2Float, float2Double)

-- | A unit quaternion in (x, y, z, w) order. Opposite signs encode the
-- same orientation. Equality compares the stored quaternion components.
newtype Rotation = Rotation Vec4 deriving (Eq, Show)

data RotationError = InvalidQuaternion | InvalidRotationAxis | NonFiniteAngle
  deriving (Eq, Show)

identityRotation :: Rotation
identityRotation = Rotation (Vec4 0 0 0 1)

quaternionRotation :: Vec4 -> Either RotationError Rotation
quaternionRotation q@(Vec4 x y z w)
  | not (finite4 q) || largest == 0 = Left InvalidQuaternion
  | otherwise = Right (unitQuaternion (Vec4 (x / largest) (y / largest) (z / largest) (w / largest)))
  where
    largest = max (max (abs x) (abs y)) (max (abs z) (abs w))

rotationQuaternion :: Rotation -> Vec4
rotationQuaternion (Rotation q) = q

-- | A positive angle follows the right-hand rule about the axis. Angles
-- throughout this module are radians.
axisAngle :: Vec3 -> Float -> Either RotationError Rotation
axisAngle (Vec3 x y z) angle
  | not (finite angle) = Left NonFiniteAngle
  | not (finite x && finite y && finite z) || largest == 0 = Left InvalidRotationAxis
  | otherwise = Right (unitQuaternion (Vec4 (s * ax) (s * ay) (s * az) (cos half)))
  where
    largest = max (abs x) (max (abs y) (abs z))
    ax = x / largest
    ay = y / largest
    az = z / largest
    half = angle * 0.5
    s = sin half / sqrt (ax * ax + ay * ay + az * az)

-- | Principal-axis rotations. A nonfinite angle yields the identity.
rotationX, rotationY, rotationZ :: Float -> Rotation
rotationX = principalRotation (\s c -> Vec4 s 0 0 c)
rotationY = principalRotation (\s c -> Vec4 0 s 0 c)
rotationZ = principalRotation (\s c -> Vec4 0 0 s c)

principalRotation :: (Float -> Float -> Vec4) -> Float -> Rotation
principalRotation coefficients angle
  | finite angle = unitQuaternion (coefficients (sin half) (cos half))
  | otherwise = identityRotation
  where
    half = angle * 0.5

-- | Apply the second rotation, then the first.
composeRotation :: Rotation -> Rotation -> Rotation
composeRotation (Rotation (Vec4 ax ay az aw)) (Rotation (Vec4 bx by bz bw)) =
  unitQuaternion (Vec4
    (aw * bx + ax * bw + ay * bz - az * by)
    (aw * by - ax * bz + ay * bw + az * bx)
    (aw * bz + ax * by - ay * bx + az * bw)
    (aw * bw - ax * bx - ay * by - az * bz))

-- | Shortest-arc spherical interpolation. Samples outside [0,1] use the
-- closest endpoint. A NaN sample uses the first endpoint.
interpolateRotation :: Float -> Rotation -> Rotation -> Rotation
interpolateRotation t from@(Rotation p) to@(Rotation q)
  | not (t > 0) = from
  | t >= 1 = to
  | cosine > 0.9995 = unitQuaternion (mix4 (1 - t) p t sameHemisphere)
  | otherwise = unitQuaternion (mix4 left p right sameHemisphere)
  where
    dot = dot4 p q
    sameHemisphere = if dot < 0 then scale4 (-1) q else q
    cosine = min 1 (abs dot)
    angle = acos cosine
    denominator = sin angle
    left = sin ((1 - t) * angle) / denominator
    right = sin (t * angle) / denominator

-- All callers first bound the components and ensure a nonzero length.
unitQuaternion :: Vec4 -> Rotation
unitQuaternion q = Rotation (scale4 (recip (sqrt (dot4 q q))) q)

-- | Translation, rotation, and scale. A point is scaled, rotated, then
-- translated. Translation is expressed in the parent coordinate system.
data Transform = Transform !Vec3 !Rotation !Vec3 deriving (Eq, Show)

identityTransform :: Transform
identityTransform = Transform (Vec3 0 0 0) identityRotation (Vec3 1 1 1)

-- | Interpolate two local transforms. Translation and scale vary linearly.
-- Rotation follows 'interpolateRotation'.
interpolateTransform :: Float -> Transform -> Transform -> Transform
interpolateTransform t from@(Transform positionA rotationA scaleA) to@(Transform positionB rotationB scaleB)
  | not (t > 0) = from
  | t >= 1 = to
  | otherwise = Transform (lerp3 positionA positionB) (interpolateRotation t rotationA rotationB) (lerp3 scaleA scaleB)
  where
    amount = float2Double t
    lerp a b = double2Float ((1 - amount) * float2Double a + amount * float2Double b)
    lerp3 (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (lerp ax bx) (lerp ay by) (lerp az bz)

transformMatrix :: Transform -> Mat4
transformMatrix = affineMatrix . transformAffine

-- Three rows, with the homogeneous fourth row implicitly (0,0,0,1).
-- This is also the layout used to pass positions to a shader.
data Affine = Affine {-# UNPACK #-} !Vec4 {-# UNPACK #-} !Vec4 {-# UNPACK #-} !Vec4
  deriving (Eq, Show)

affineMatrix :: Affine -> Mat4
affineMatrix (Affine (Vec4 xx xy xz tx) (Vec4 yx yy yz ty) (Vec4 zx zy zz tz)) =
  mat4FromColumns (Vec4 xx yx zx 0) (Vec4 xy yy zy 0) (Vec4 xz yz zz 0) (Vec4 tx ty tz 1)

transformAffine :: Transform -> Affine
transformAffine (Transform (Vec3 tx ty tz) rotation (Vec3 sx sy sz)) =
  Affine (Vec4 (sx * xx) (sy * xy) (sz * xz) tx)
         (Vec4 (sx * yx) (sy * yy) (sz * yz) ty)
         (Vec4 (sx * zx) (sy * zy) (sz * zz) tz)
  where
    (Vec3 xx yx zx, Vec3 xy yy zy, Vec3 xz yz zz) = rotationBasis rotation

inverseBindAffine :: Transform -> Maybe Affine
inverseBindAffine (Transform (Vec3 tx ty tz) rotation (Vec3 sx sy sz))
  | sx == 0 || sy == 0 || sz == 0 = Nothing
  | finiteAffine inverse = Just inverse
  | otherwise = Nothing
  where
    (x, y, z) = rotationBasis rotation
    inverse = Affine (inverseRow sx x) (inverseRow sy y) (inverseRow sz z)
    inverseRow s (Vec3 a b c) =
      let ra = a / s
          rb = b / s
          rc = c / s
      in Vec4 ra rb rc (-(ra * tx + rb * ty + rc * tz))

rotationBasis :: Rotation -> (Vec3, Vec3, Vec3)
rotationBasis (Rotation (Vec4 x y z w)) =
  ( Vec3 (1 - yy - zz) (xy + wz) (xz - wy)
  , Vec3 (xy - wz) (1 - xx - zz) (yz + wx)
  , Vec3 (xz + wy) (yz - wx) (1 - xx - yy)
  )
  where
    twoX = 2 * x
    twoY = 2 * y
    twoZ = 2 * z
    xx = x * twoX
    xy = x * twoY
    xz = x * twoZ
    yy = y * twoY
    yz = y * twoZ
    zz = z * twoZ
    wx = w * twoX
    wy = w * twoY
    wz = w * twoZ

composeAffine :: Affine -> Affine -> Affine
composeAffine (Affine a b c) (Affine p q (Vec4 rx ry rz rw)) = Affine (through a) (through b) (through c)
  where
    through (Vec4 x y z t) = case mix4 x p y q of
      Vec4 i j k d -> Vec4 (i + z * rx) (j + z * ry) (k + z * rz) (d + z * rw + t)

mix4 :: Float -> Vec4 -> Float -> Vec4 -> Vec4
mix4 a (Vec4 px py pz pw) b (Vec4 qx qy qz qw) =
  Vec4 (a * px + b * qx) (a * py + b * qy) (a * pz + b * qz) (a * pw + b * qw)

scale4 :: Float -> Vec4 -> Vec4
scale4 s (Vec4 x y z w) = Vec4 (s * x) (s * y) (s * z) (s * w)

dot4 :: Vec4 -> Vec4 -> Float
dot4 (Vec4 x y z w) (Vec4 i j k l) = x * i + y * j + z * k + w * l

finiteAffine :: Affine -> Bool
finiteAffine (Affine p q r) = finite4 p && finite4 q && finite4 r

finite4 :: Vec4 -> Bool
finite4 (Vec4 x y z w) = finite x && finite y && finite z && finite w

finite :: Float -> Bool
finite x = abs x < 1 / 0
