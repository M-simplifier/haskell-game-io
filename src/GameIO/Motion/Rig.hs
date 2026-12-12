module GameIO.Motion.Rig
  ( Joint(..)
  , JointSpec(..)
  , Rig
  , MotionError(..)
  , makeRig
  , jointCount
  , Pose
  , bindPose
  , makePose
  , poseWith
  , jointLocal
  , interpolatePose
  , JointMatrices
  , modelMatrices
  , jointMatrix
  , poseRig
  , skinAffines
  ) where

import Control.Monad (unless)
import Data.Array (Array, Ix, assocs, bounds, inRange, listArray, rangeSize, (!), (//))
import qualified Data.Set as Set
import GameIO.Graphics.Plan (Mat4)
import GameIO.Motion.Transform

-- | Zero-based slot in a rig's declared order.
newtype Joint = Joint Int deriving (Eq, Ord, Show, Ix)

-- | Parent and bind-local transform. A root has no parent. A child must
-- appear after its parent in the rig declaration.
data JointSpec = JointSpec !(Maybe Joint) !Transform deriving (Eq, Show)

type JointArray a = Array Joint a

data Rig = Rig !(JointArray (Maybe Joint)) !(JointArray Transform) !JointMatrices !(JointArray Affine)
  deriving (Show)

instance Eq Rig where
  Rig parents locals _ _ == Rig otherParents otherLocals _ _ =
    parents == otherParents && locals == otherLocals

data MotionError
  = EmptyRig
  | ParentMustPrecede !Joint !Joint
  | InvalidInverseBind !Joint
  | PoseLengthMismatch !Int !Int
  | UnknownJoint !Joint
  | RepeatedJoint !Joint
  | InvalidModelTransform !Joint
  | IncompatiblePoses
  | InvalidSkinTransform !Joint
  deriving (Eq, Show)

-- | Validate a parent-first skeleton and compute its inverse binds once.
-- The skeleton may have several roots. A bind scale must be invertible.
makeRig :: [JointSpec] -> Either MotionError Rig
makeRig [] = Left EmptyRig
makeRig specs = do
  mapM_ checkParent (assocs parents)
  inverseLocals <- indexed <$> traverse inverseLocal (assocs locals)
  present <- solveModels parents locals
  let inverseBinds = solveHierarchy (flip composeAffine) parents inverseLocals
  checkFinite InvalidInverseBind inverseBinds
  Right (Rig parents locals present inverseBinds)
  where
    parents = indexed [parent | JointSpec parent _ <- specs]
    locals = indexed [local | JointSpec _ local <- specs]
    inverseLocal (joint, local) =
      maybe (Left (InvalidInverseBind joint)) Right (inverseBindAffine local)
    checkParent (child, Just parent)
      | parent < Joint 0 || parent >= child = Left (ParentMustPrecede child parent)
    checkParent _ = Right ()

jointCount :: Rig -> Int
jointCount (Rig parents _ _ _) = rangeSize (bounds parents)

data Pose = Pose !Rig !(JointArray Transform) !JointMatrices deriving (Eq, Show)

-- | Start from the rig's bind-local transforms.
bindPose :: Rig -> Pose
bindPose rig@(Rig _ locals models _) = Pose rig locals models

-- | Replace every local transform in the rig's declared order.
makePose :: Rig -> [Transform] -> Either MotionError Pose
makePose rig locals
  | count /= jointCount rig = Left (PoseLengthMismatch (jointCount rig) count)
  | otherwise = solvePose rig (indexed locals)
  where
    count = length locals

-- | Replace selected local transforms. Positions are absolute in the parent
-- frame, so retain a joint's bind translation to rotate about its hinge.
poseWith :: Pose -> [(Joint, Transform)] -> Either MotionError Pose
poseWith pose [] = Right pose
poseWith (Pose rig locals _) overrides = do
  checkOverrides Set.empty overrides
  solvePose rig (locals // overrides)
  where
    checkOverrides _ [] = Right ()
    checkOverrides seen ((joint, _) : rest)
      | not (inRange (bounds locals) joint) = Left (UnknownJoint joint)
      | Set.member joint seen = Left (RepeatedJoint joint)
      | otherwise = checkOverrides (Set.insert joint seen) rest

jointLocal :: Pose -> Joint -> Maybe Transform
jointLocal (Pose _ locals _) = lookupJoint locals

-- | Interpolate in each joint's local coordinate system before evaluating the
-- hierarchy. Both poses must use the same topology and bind transforms.
interpolatePose :: Float -> Pose -> Pose -> Either MotionError Pose
interpolatePose t from@(Pose rig a _) to@(Pose other b _)
  | rig /= other = Left IncompatiblePoses
  | not (t > 0) = Right from
  | t >= 1 = Right to
  | otherwise = solvePose rig (zipJoints (interpolateTransform t) a b)

poseRig :: Pose -> Rig
poseRig (Pose rig _ _) = rig

solvePose :: Rig -> JointArray Transform -> Either MotionError Pose
solvePose rig@(Rig parents _ _ _) locals = Pose rig locals <$> solveModels parents locals

newtype JointMatrices = JointMatrices (JointArray Affine) deriving (Eq, Show)

-- | Joint-local to model-space matrices, for attachments and rigid parts.
-- Pre-multiply by the actor's world matrix to place those parts in a scene.
modelMatrices :: Pose -> JointMatrices
modelMatrices (Pose _ _ matrices) = matrices

jointMatrix :: JointMatrices -> Joint -> Maybe Mat4
jointMatrix (JointMatrices matrices) joint = affineMatrix <$> lookupJoint matrices joint

skinAffines :: Pose -> Either MotionError (JointArray Affine)
skinAffines (Pose (Rig _ _ _ inverseBinds) _ (JointMatrices models)) = do
  let matrices = zipJoints composeAffine models inverseBinds
  checkFinite InvalidSkinTransform matrices
  Right matrices

solveModels :: JointArray (Maybe Joint) -> JointArray Transform -> Either MotionError JointMatrices
solveModels parents locals = do
  let models = solveHierarchy composeAffine parents (fmap transformAffine locals)
  checkFinite InvalidModelTransform models
  Right (JointMatrices models)

solveHierarchy :: (Affine -> Affine -> Affine) -> JointArray (Maybe Joint) -> JointArray Affine -> JointArray Affine
solveHierarchy accumulate parents locals = models
  where
    -- Parents refer only to earlier slots. Callers force the results in slot
    -- order with checkFinite, including for deep chains. The arrays share bounds.
    models = listArray (bounds parents) [worldFrom joint local | (joint, local) <- assocs locals]
    worldFrom joint local = case parents ! joint of
      Nothing -> local
      Just parent -> accumulate (models ! parent) local

checkFinite :: (Joint -> MotionError) -> JointArray Affine -> Either MotionError ()
checkFinite failure matrices = mapM_ check (assocs matrices)
  where
    check (joint, matrix) = unless (finiteAffine matrix) (Left (failure joint))

indexed :: [a] -> JointArray a
indexed xs = listArray (Joint 0, Joint (length xs - 1)) xs

zipJoints :: (a -> b -> c) -> JointArray a -> JointArray b -> JointArray c
zipJoints f a b = listArray (bounds a) [f value (b ! joint) | (joint, value) <- assocs a]

lookupJoint :: JointArray a -> Joint -> Maybe a
lookupJoint values joint
  | inRange (bounds values) joint = Just (values ! joint)
  | otherwise = Nothing
