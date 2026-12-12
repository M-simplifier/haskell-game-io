-- | A picture is a pure description. A compositor owns the transient images
-- for any number of pictures on one renderer. The window, if any, is optional
-- until 'present'.
module GameIO.Graphics.Compositor
  ( Picture(..), Layer(..), Size(..), Recipe, colorOf, depthOf
  , Policy(..), PictureError(..), Target(..), PicturePlan
  , planPicture, pictureSteps, pictureSavings
  , Compositor, CompositorError(..), withCompositor, withPolicy, trim
  , present, presentReadback, photograph, rehearse, rehearsalReport, submitPicture, submitPhotograph
  ) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Exception (Exception, bracket, finally, mask_, onException, throwIO)
import Control.Monad (unless, void)
import Data.IORef
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Word (Word64)
import GameIO.Graphics
import GameIO.Graphics.Graph (Policy(..))
import GameIO.Graphics.Graph qualified as G

-- | 'Divide' rounds both axes up, so that odd edge pixels are covered.
data Size = Full | Divide !Int | Fixed !Int !Int deriving (Eq, Ord, Show)

type Recipe k = G.Recipe k Texture

data Layer k = Layer !k !TargetFormat !Size (Recipe k Frame)
data Picture k = Picture [Layer k] (Recipe k Frame)

colorOf, depthOf :: k -> Recipe k Texture
colorOf key = G.sample key G.Colour
depthOf key = G.sample key G.Depth

data Target = Target !TargetFormat !Int !Int deriving (Eq, Ord, Show)
type PicturePlan k = G.Schedule k Target Texture Frame

data PictureError k
  = BadCanvas !Int !Int
  | BadSize !k !Size
  | BadGraph !(G.GraphError k)
  deriving (Eq, Show)

planPicture :: Ord k => Policy -> (Int, Int) -> Picture k
            -> Either (PictureError k) (PicturePlan k)
planPicture policy (w, h) (Picture layers output)
  | w <= 0 || h <= 0 = Left (BadCanvas w h)
  | otherwise = do
      stages <- traverse stage layers
      either (Left . BadGraph) Right (G.compile policy stages (Target RGBA8 w h) output)
  where
    stage (Layer k fmt size body) = do
      let up n d = 1 + (n - 1) `quot` d
      target <- case size of
        Full -> Right (Target fmt w h)
        Divide d | d > 0 -> Right (Target fmt (up w d) (up h d))
        Fixed x y | x > 0 && y > 0 -> Right (Target fmt x y)
        _ -> Left (BadSize k size)
      pure (G.Stage k target body)

pictureSteps :: PicturePlan k -> [G.Step k Target]
pictureSteps = G.steps

-- | Logical colour + D32 payload bytes avoided by reusing targets in one
-- offscreen picture. Driver tiling, alignment and cached images are excluded.
pictureSavings :: PicturePlan k -> Integer
pictureSavings plan =
  sum (map (payload . G.stepSlot) (G.steps plan)) - sum (map payload (G.slots plan))
  where
    payload (G.Slot (Target fmt w h) _) =
      toInteger w * toInteger h * (if fmt == RGBA8 then 8 else 12)

type Pool = Map.Map (G.Slot Target) RenderTarget
data Cache = Cache !(Int, Int) !Pool !(Set.Set (G.Slot Target))
data Compositor = Compositor !Renderer !Policy !ThreadId !(IORef (Maybe Cache))

data CompositorError
  = CompositorClosed
  | WrongCompositorThread
  | InvalidCanvas !Int !Int
  | InvalidLayer !String !Size
  | DuplicateLayer !String
  | MissingLayer !(Maybe String) !String
  | LayerCycle !(NonEmpty String)
  | LostTarget !(G.Slot Target)
  | LostInput !String
  deriving (Eq, Show)

instance Exception CompositorError

withCompositor :: Renderer -> (Compositor -> IO a) -> IO a
withCompositor = withPolicy Reuse

withPolicy :: Policy -> Renderer -> (Compositor -> IO a) -> IO a
withPolicy policy renderer = bracket open close
  where
    open = Compositor renderer policy <$> myThreadId <*> newIORef (Just emptyCache)
    close (Compositor _ _ _ ref) = do
      previous <- atomicModifyIORef' ref $ \v -> (Nothing, v)
      mapM_ (\(Cache _ pool _) -> retire renderer pool) previous

emptyCache :: Cache
emptyCache = Cache (0, 0) Map.empty Set.empty

readCache :: Compositor -> IO Cache
readCache (Compositor _ _ owner ref) = do
  caller <- myThreadId
  unless (owner == caller) (throwIO WrongCompositorThread)
  readIORef ref >>= maybe (throwIO CompositorClosed) pure

retire :: Renderer -> Pool -> IO ()
retire renderer = foldr (\image rest -> destroyRenderTarget renderer image `finally` rest) (pure ())

-- | Forget cached targets without discarding user-owned meshes and materials.
trim :: Compositor -> IO ()
trim c@(Compositor renderer _ _ ref) = mask_ $ do
  Cache _ pool _ <- readCache c
  writeIORef ref (Just emptyCache)
  retire renderer pool

-- Keep one previous working set for alternating lenses. In particular, a
-- sequence of resizes cannot turn into an unbounded target pool. Allocate the
-- replacement transactionally: a failed acquisition leaves the old set live.
reserve :: Compositor -> (Int, Int) -> Set.Set (G.Slot Target) -> IO Pool
reserve c@(Compositor renderer _ _ ref) size needed = mask_ $ do
  Cache oldSize old lastSet <- readCache c
  let keep = if oldSize == size then Set.union lastSet needed else needed
      (reused, expired) = Map.partitionWithKey (\k _ -> Set.member k keep) old
      acquire [] = pure Map.empty
      acquire (key@(G.Slot (Target fmt w h) _) : rest) = do
        image <- createRenderTarget renderer fmt w h
        (Map.insert key image <$> acquire rest) `onException` destroyRenderTarget renderer image
  additional <- acquire (Set.toAscList (needed Set.\\ Map.keysSet reused))
  let current = Map.union reused additional
  writeIORef ref (Just (Cache size current needed))
  retire renderer expired
  pure current

checkPlan :: (Ord k, Show k) => Policy -> (Int, Int) -> Picture k -> IO (PicturePlan k)
checkPlan policy size picture = either (throwIO . problem) pure (planPicture policy size picture)
  where
    problem (BadCanvas w h) = InvalidCanvas w h
    problem (BadSize key size') = InvalidLayer (show key) size'
    problem (BadGraph graph) = case graph of
      G.DuplicateStage k -> DuplicateLayer (show k)
      G.MissingStage from k -> MissingLayer (show <$> from) (show k)
      G.DependencyCycle path -> LayerCycle (show <$> path)

lookupImage :: Pool -> G.Slot Target -> IO RenderTarget
lookupImage pool slot = maybe (throwIO (LostTarget slot)) pure (Map.lookup slot pool)

resolvePicture :: (Ord k, Show k) => PicturePlan k -> Pool -> IO ([RenderPass], Frame)
resolvePicture plan pool = do
  let attachment slot part = case part of
        G.Colour -> renderTargetTexture <$> Map.lookup slot pool
        G.Depth -> renderTargetDepth <$> Map.lookup slot pool
      problem (G.MissingStorage slot _) = LostTarget slot
      problem (G.UnknownInput k) = LostInput (show k)
  (stages, final) <- either (throwIO . problem) pure (G.run attachment plan)
  passes <- traverse (\(slot, frame) -> flip RenderPass frame <$> lookupImage pool slot) stages
  pure (passes, final)

offscreen :: (Ord k, Show k) => (Renderer -> [RenderPass] -> RenderTarget -> IO a)
          -> Compositor -> (Int, Int) -> Picture k -> IO a
offscreen consume c@(Compositor renderer policy _ _) size picture = do
  plan <- checkPlan policy size picture
  pool <- reserve c size (Set.fromList (G.slots plan))
  target <- lookupImage pool (G.outputSlot plan)
  (passes, final) <- resolvePicture plan pool
  consume renderer (passes ++ [RenderPass target final]) target

-- | The last pass writes directly to the swapchain. Supply the actual
-- framebuffer dimensions so the same projection is used by all layers.
present :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO FrameStatus
present = surface renderPasses

-- | Synchronous screenshot from the swapchain. Presentation may defer or
-- resize, in which case there is no screenshot. Use 'photograph' for a
-- deterministic offscreen render independent of the window system.
presentReadback :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k
                -> IO (FrameStatus, Maybe FramePixels)
presentReadback = surface renderPassesReadback

surface :: (Ord k, Show k) => (Renderer -> [RenderPass] -> Frame -> IO a)
        -> Compositor -> (Int, Int) -> Picture k -> IO a
surface consume c@(Compositor renderer policy _ _) size picture = do
  plan <- checkPlan policy size picture
  let intermediates = Set.fromList [G.stepSlot s | s <- G.steps plan, Just _ <- [G.stepName s]]
  pool <- reserve c size intermediates
  (passes, final) <- resolvePicture plan pool
  consume renderer passes final

photograph :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO FramePixels
photograph = offscreen renderOffscreenReadback

-- | Exercise the actual offscreen drawing work without advancing a game clock.
-- This cannot warm a different swapchain format or a different material.
rehearse :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO ()
rehearse c size = void . rehearsalReport c size

rehearsalReport :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO FrameReport
rehearsalReport = offscreen (\renderer passes _ -> prewarmOffscreen renderer passes)

submitPicture :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO Word64
submitPicture = offscreen (\renderer passes _ -> submitOffscreen renderer passes)

submitPhotograph :: (Ord k, Show k) => Compositor -> (Int, Int) -> Picture k -> IO Readback
submitPhotograph = offscreen submitOffscreenReadback
