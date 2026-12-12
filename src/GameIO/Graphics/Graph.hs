{-# LANGUAGE RankNTypes #-}

-- | A picture describes its own dependencies. Inspecting a recipe cannot run
-- a draw, and resolving it cannot introduce a new texture dependency.
module GameIO.Graphics.Graph
  ( Recipe, Attachment(..), sample, dependencies
  , Stage(..), Policy(..), GraphError(..)
  , Schedule, compile, run, ResolveError(..), steps, discarded
  , Step(..), Slot(..), outputSlot, slots
  ) where

import Control.Monad (foldM)
import Data.Functor.Const (Const(..))
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

data Attachment = Colour | Depth deriving (Eq, Ord, Show)

-- | Static composition, with no way to inspect a texture before selecting the
-- next input. The same expression serves the planner and the frame builder.
newtype Recipe k t a = Recipe
  (forall f. Applicative f => (k -> Attachment -> f t) -> f a)

instance Functor (Recipe k t) where
  fmap f (Recipe make) = Recipe $ \get -> fmap f (make get)

instance Applicative (Recipe k t) where
  pure a = Recipe $ \_ -> pure a
  Recipe f <*> Recipe x = Recipe $ \get -> f get <*> x get

sample :: k -> Attachment -> Recipe k t t
sample key part = Recipe $ \get -> get key part

dependencies :: Ord k => Recipe k t a -> [(k, Attachment)]
dependencies (Recipe make) =
  Set.toAscList $ getConst $ make (\k part -> Const (Set.singleton (k, part)))

-- | A descriptor @d@ must represent /all/ storage requirements of a target.
data Stage k d t a = Stage !k !d (Recipe k t a)

-- | 'Distinct' is a useful control when investigating lifetime bugs.
data Policy = Reuse | Distinct deriving (Eq, Show)

data GraphError k
  = DuplicateStage !k
  | MissingStage !(Maybe k) !k
  | DependencyCycle !(NonEmpty k)
  deriving (Eq, Show)

-- | The index is local to one storage descriptor.
data Slot d = Slot !d !Int deriving (Eq, Ord, Show)

-- | Consecutive indices start at zero. 'Nothing' names the final output.
-- Lifetimes include the last reader. A pass may never alias one of its inputs.
data Step k d = Step
  { stepName :: !(Maybe k)
  , stepSlot :: !(Slot d)
  , stepReads :: ![(k, Attachment)]
  , stepIndex :: !Int
  , lastReader :: !Int
  } deriving (Eq, Show)

data Scheduled k d t a = Scheduled !(Step k d) (Recipe k t a)

data Schedule k d t a = Schedule
  ![Scheduled k d t a] !(Scheduled k d t a) !(Map.Map k (Slot d)) ![k]

steps :: Schedule k d t a -> [Step k d]
steps (Schedule work result _ _) = map details work ++ [details result]
  where details (Scheduled info _) = info

discarded :: Schedule k d t a -> [k]
discarded (Schedule _ _ _ unused) = unused

outputSlot :: Schedule k d t a -> Slot d
outputSlot (Schedule _ (Scheduled info _) _ _) = stepSlot info

slots :: Ord d => Schedule k d t a -> [Slot d]
slots = Set.toAscList . Set.fromList . map stepSlot . steps

-- | Only stages reachable from the output are inspected. Duplicate definitions
-- are always rejected. Independent readers are visited in ascending key order.
compile :: (Ord k, Ord d) => Policy -> [Stage k d t a] -> d -> Recipe k t a
        -> Either (GraphError k) (Schedule k d t a)
compile policy stages finalDescriptor output = do
  definitions <- foldM insert Map.empty stages
  let finalReads = dependencies output
  (seen, reverseOrder) <- foldM (visit definitions Set.empty [] Nothing)
    (Set.empty, []) (map fst finalReads)
  let ordered = reverse reverseOrder
      finalIndex = length ordered
      ends = List.foldl' mark Map.empty
        (zip [0..] (map (\(_, _, inputs, _) -> inputs) ordered ++ [finalReads]))
      initial = Allocation Map.empty Map.empty Map.empty
      arrange (allocation, acc) (i, (key, desc, inputs, body)) =
        let end = Map.findWithDefault finalIndex key ends
            (slot, next) = allocate policy i end desc allocation
            info = Step (Just key) slot inputs i end
        in (next, Scheduled info body : acc)
      (allocated, reverseJobs) = List.foldl' arrange (initial, []) (zip [0..] ordered)
      (finalSlot, _) = allocate policy finalIndex finalIndex finalDescriptor allocated
      result = Scheduled (Step Nothing finalSlot finalReads finalIndex finalIndex) output
      bindings = Map.fromList [(k, stepSlot s) | Scheduled s _ <- reverseJobs, Just k <- [stepName s]]
      unused = Set.toAscList (Map.keysSet definitions Set.\\ seen)
  pure $ Schedule (reverse reverseJobs) result bindings unused
  where
    insert m (Stage key desc body)
      | Map.member key m = Left (DuplicateStage key)
      | otherwise = Right (Map.insert key (desc, body) m)
    mark m (i, inputs) = List.foldl' (\acc (k, _) -> Map.insert k i acc) m inputs
    visit defs path chain parent state@(seen, _) key
      | Set.member key seen = Right state
      | Set.member key path =
          Left (DependencyCycle (key :| (reverse (takeWhile (/= key) chain) ++ [key])))
      | otherwise = case Map.lookup key defs of
          Nothing -> Left (MissingStage parent key)
          Just (desc, body) -> do
            let readsHere = dependencies body
            (done, jobs) <- foldM (visit defs (Set.insert key path) (key:chain) (Just key))
              state (map fst readsHere)
            pure (Set.insert key done, (key, desc, readsHere, body) : jobs)

-- Active allocations are returned to a per-descriptor free list just after
-- their last read. For a fixed order this interval colouring uses exactly the
-- peak number of simultaneously live targets of each descriptor.
data Allocation d = Allocation !(Map.Map Int [Slot d]) !(Map.Map d [Int]) !(Map.Map d Int)

allocate :: Ord d => Policy -> Int -> Int -> d -> Allocation d -> (Slot d, Allocation d)
allocate policy i end desc (Allocation releases available counts) =
  let release m (Slot d n) = Map.insertWith (++) d [n] m
      free = List.foldl' release available (Map.findWithDefault [] i releases)
      (index, remaining, next) = case Map.lookup desc free of
        Just (n:ns) -> (n, Map.insert desc ns free, counts)
        _ -> let n = Map.findWithDefault 0 desc counts
             in (n, free, Map.insert desc (n + 1) counts)
      slot = Slot desc index
      future = case policy of
        Reuse -> Map.insertWith (++) (end + 1) [slot] (Map.delete i releases)
        Distinct -> releases
  in (slot, Allocation future remaining next)

data ResolveError k d = UnknownInput !k | MissingStorage !(Slot d) !Attachment
  deriving (Eq, Show)

-- | Resolve only reads declared by the recipe. The output is separate so a
-- swapchain backend may present directly instead of copying a final texture.
run :: Ord k => (Slot d -> Attachment -> Maybe t)
    -> Schedule k d t a -> Either (ResolveError k d) ([(Slot d, a)], a)
run fetch (Schedule work (Scheduled _ result) bindings _) =
  (,) <$> traverse render work <*> build result
  where
    render (Scheduled info body) = (,) (stepSlot info) <$> build body
    build (Recipe body) = body $ \key part ->
      case Map.lookup key bindings of
        Nothing -> Left (UnknownInput key)
        Just slot -> maybe (Left (MissingStorage slot part)) Right (fetch slot part)
