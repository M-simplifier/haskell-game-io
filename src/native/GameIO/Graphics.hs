{-# LANGUAGE PatternSynonyms #-}

module GameIO.Graphics
  ( Renderer
  , Mesh
  , InstanceTemplate
  , Instances
  , Texture
  , RenderTarget
  , Material
  , MaterialConfig(..)
  , PipelineMode(..)
  , ShaderInputs(..)
  , TargetFormat(..)
  , FloatTextureFormat(..)
  , RenderPass(..)
  , TextureFilter(..)
  , WorldDraw(WorldDraw, WorldDrawWith, WorldMeshes, WorldMeshesWith, WorldInstances, WorldStream, WorldGenerate, WorldField)
  , worldWritesDepth, shadowCaster
  , OverlayBatch(..)
  , ClipRect(..)
  , Frame(Frame, FrameWithBackground, frameClear, frameWorld, frameOverlay)
  , FrameStatus(..)
  , FramePixels(..)
  , FrameMetrics(..)
  , FrameReport(..)
  , PassMetrics(..)
  , Readback
  , readbackSubmission
  , GraphicsError(..)
  , VulkanError(..)
  , withRenderer
  , withOffscreenRenderer
  , rendererAdapterName
  , createMesh
  , destroyMesh
  , createInstanceTemplate
  , destroyInstanceTemplate
  , createInstances
  , destroyInstances
  , createTextureRGBA8
  , createTextureRGBA8With
  , createTextureFloat32
  , destroyTexture
  , createRenderTarget
  , destroyRenderTarget
  , renderTargetTexture
  , renderTargetDepth
  , createMaterial
  , destroyMaterial
  , renderFrame
  , renderFrameReadback
  , renderPasses
  , renderPassesReadback
  , renderOffscreen
  , submitOffscreen
  , prewarmOffscreen
  , renderOffscreenReadback
  , submitOffscreenReadback
  , pollReadback
  , awaitReadback
  , rendererLastReport
  , drainReports
  , rendererLastMetrics
  , rendererLastSubmission
  , waitRenderer
  , module GameIO.Graphics.Plan
  ) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Exception (Exception, bracket, catch, finally, mask_, onException, throwIO)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.Foldable as Foldable
import qualified Data.IntMap.Strict as IntMap
import Data.IORef
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (isJust, maybeToList)
import Data.Unique (Unique, newUnique)
import Foreign
import GameIO.Graphics.Plan
import GameIO.Graphics.Shader
  ( FragmentShader(..), defaultVertexShader, defaultFragmentShader, TextureSlot, VertexShader
  , compileFragmentShader, compileVertexShader, compileInstancedVertexShader
  , textureSlotIndex, uniformBytes, uniformSlots
  )
import GameIO.Graphics.Vulkan.Flight
import GameIO.Graphics.Vulkan.Layout
import GameIO.Graphics.Vulkan.Lifetime
import GameIO.Graphics.Vulkan.Pipeline
import GameIO.Graphics.Vulkan.Raw
import GameIO.Graphics.Vulkan.Readback
import GameIO.Graphics.Vulkan.Resources
import GameIO.Graphics.Vulkan.Session
import GameIO.Graphics.Vulkan.Telemetry
import GameIO.Platform.Win32 (Window, assertWindowThread, windowFramebufferSize, withWindowRenderer)
import GHC.Clock (getMonotonicTimeNSec)

data WorldDraw
  = WorldDraw !Mesh !(Maybe Texture) !Mat4
  | WorldDrawWith !Mesh !Material !ShaderInputs !Mat4
  | WorldMeshes !(NonEmpty Mesh) !(Maybe Texture) !Mat4
  | WorldMeshesWith !(NonEmpty Mesh) !Material !ShaderInputs !Mat4
  | WorldInstances !InstanceTemplate !Instances !Material !ShaderInputs !Mat4
  -- | Frame-local values. An empty stream submits no geometry.
  | WorldStream !InstanceTemplate ![InstanceData] !Material !ShaderInputs !Mat4
  | GeneratedWorld !InstanceTemplate !Int !(Int -> InstanceData) !(Ptr () -> IO ()) !Material !ShaderInputs !Mat4
  -- | Repeat a resident mesh. The vertex shader can read @InstanceIndex@ to
  -- compute the placements. A zero count submits no geometry.
  | WorldField !Mesh !InstanceCount !Material !ShaderInputs !Mat4

-- | Generate records at indices zero through count minus one. Building the
-- packing loop at the call site lets GHC eliminate intermediate records for
-- inlinable generators. The writer and its byte count stay coupled.
{-# INLINE WorldGenerate #-}
pattern WorldGenerate :: InstanceTemplate -> Int -> (Int -> InstanceData) -> Material -> ShaderInputs -> Mat4 -> WorldDraw
pattern WorldGenerate template count generate program inputs matrix <-
  GeneratedWorld template count generate _ program inputs matrix
  where
    WorldGenerate template count generate program inputs matrix =
      GeneratedWorld template count generate (writeGenerated count generate) program inputs matrix

{-# COMPLETE WorldDraw, WorldDrawWith, WorldMeshes, WorldMeshesWith, WorldInstances, WorldStream, WorldGenerate, WorldField #-}

-- | Classify a draw by its pipeline and whether its geometry is explicitly
-- empty. Resource and geometry validation, clipping, discard and depth
-- testing still take place when rendering.
worldWritesDepth :: WorldDraw -> Bool
worldWritesDepth = isJust . shadowCaster

-- | Replay just the depth of a draw. Reuse the original vertex program,
-- discard condition, explicit depth and comparison. Skip blended draws
-- and empty streams. Apply any camera change before this transformation.
-- User shader bindings are retained because vertex and coverage expressions
-- may sample them. Simple textured meshes no longer sample colour.
--
-- Materials in the result borrow their original resources. Keep the
-- originals alive until submission. No new user-owned handles are created.
shadowCaster :: WorldDraw -> Maybe WorldDraw
shadowCaster draw = case draw of
  WorldDraw mesh _ m -> Just (WorldDrawWith mesh MeshCaster empty m)
  WorldMeshes meshes _ m -> Just (WorldMeshesWith meshes MeshCaster empty m)
  WorldDrawWith mesh p inputs m -> (\q -> WorldDrawWith mesh q inputs m) <$> caster p
  WorldMeshesWith meshes p inputs m -> (\q -> WorldMeshesWith meshes q inputs m) <$> caster p
  WorldInstances t xs p inputs m -> (\q -> WorldInstances t xs q inputs m) <$> caster p
  WorldStream _ [] _ _ _ -> Nothing
  WorldStream t xs p inputs m -> (\q -> WorldStream t xs q inputs m) <$> caster p
  GeneratedWorld _ 0 _ _ _ _ _ -> Nothing
  GeneratedWorld t n f write p inputs m ->
    (\q -> GeneratedWorld t n f write q inputs m) <$> caster p
  WorldField mesh n p inputs m
    | instanceCountValue n == 0 -> Nothing
    | otherwise -> (\q -> WorldField mesh n q inputs m) <$> caster p
  where
    empty = ShaderInputs [] []
    caster MeshCaster = Just MeshCaster
    caster (Material mode _ resource)
      | pipelineWritesDepth mode = Just (Material mode KeepColour resource)
      | otherwise = Nothing

data ClipRect = ClipRect !Int !Int !Int !Int deriving (Eq, Show)

data OverlayBatch
  = OverlayBatch !(Maybe Texture) ![Vertex]
  | ClippedOverlay !ClipRect !(Maybe Texture) ![Vertex]
  | OverlayBatchWith !(Maybe ClipRect) !Material !ShaderInputs ![Vertex]

data Frame
  = Frame
      { frameClear :: !Color
      , frameWorld :: ![WorldDraw]
      , frameOverlay :: ![OverlayBatch]
      }
  | FrameWithBackground
      { frameClear :: !Color
      , frameBackground :: ![OverlayBatch]
      , frameWorld :: ![WorldDraw]
      , frameOverlay :: ![OverlayBatch]
      }

data RenderPass = RenderPass !RenderTarget !Frame

data TargetFormat = RGBA8 | RGBA16Float deriving (Eq, Ord, Show)

data FloatTextureFormat = R32Float | RGBA32Float deriving (Eq, Show)

data MaterialConfig = MaterialConfig !PipelineMode !VertexShader !FragmentShader
data ShaderInputs = ShaderInputs ![(TextureSlot, Texture)] ![Vec4]

data FrameStatus = FramePresented | FrameMinimized | FrameDeferred | FrameRecreatePending
  deriving (Eq, Show)

data GraphicsError
  = RendererClosed
  | RendererFaulted
  | NoPresentationSurface
  | WrongRendererThread
  | ForeignResource
  | ResourceReleased
  | InvalidTexture !Int !Int !Int
  | InvalidOverlayVertexCount !Int
  | OverlayTooLarge
  | SurfaceReadbackUnavailable
  | InvalidTargetSize !Int !Int
  | TargetFormatUnavailable !TargetFormat
  | FloatTextureFormatUnavailable !FloatTextureFormat
  | BorrowedTargetTexture
  | InvalidPass !PassError
  | MaterialRoleMismatch !PipelineMode
  | DuplicateTextureSlot
  | InvalidShaderParameters
  | InvalidInstanceTemplate
  | InvalidInstances
  | FrameParameterBufferTooLarge
  deriving (Eq, Show)

instance Exception GraphicsError

data Resource value = Resource !Unique !Int !Word64 !(IORef (Maybe value))
newtype Mesh = Mesh (Resource ResidentMesh)
newtype InstanceTemplate = InstanceTemplate (Resource ResidentVertexStream)
newtype Instances = Instances (Resource ResidentVertexStream)
newtype RenderTarget = RenderTarget (Resource ResidentTarget)
data Material = Material !PipelineMode !ColourOutput !(Resource ResidentMaterial)
              | MeshCaster

data Texture
  = UploadedTexture !(Resource ResidentTexture)
  | ColorTargetTexture !RenderTarget
  | DepthTargetTexture !RenderTarget

data ResidentTarget = ResidentTarget
  { offscreenColor :: !ResidentTexture
  , offscreenDepth :: !ResidentTexture
  , offscreenWidth :: !Word32
  , offscreenHeight :: !Word32
  , offscreenFormat :: !Word32
  , offscreenPipelines :: !Pipelines
  , offscreenVersion :: !(IORef (Maybe Word64))
  }

data ResidentMaterial = ResidentMaterial
  { residentVertexWords :: ![Word32]
  , residentInstancedWords :: [Word32]
  , residentFragmentWords :: ![Word32]
  , residentCoverageWords :: [Word32]
  , residentMaterialPipelines :: !(IORef (IntMap.IntMap VkPipeline))
  , residentMaterialScope :: !Scope
  }

data Health = Healthy | Faulted | Closed deriving (Eq)

data Generation = Generation
  { generationRequestedSize :: !(Int, Int)
  , generationConfig :: !SurfaceConfig
  , generationSwapchain :: !Swapchain
  , generationDepth :: !(Pair ImageWithView)
  , generationPipelines :: !Pipelines
  , generationScope :: !Scope
  }

data Destination = Windowed !Window | Offscreen !ThreadId

data Renderer = Renderer
  { rendererDestination :: !Destination
  , rendererOwner :: !Unique
  , rendererHealth :: !(IORef Health)
  , rendererSession :: !Session
  , rendererBindings :: !Bindings
  , rendererScope :: !Scope
  , rendererPipelines :: !(IORef (IntMap.IntMap Pipelines))
  , rendererCaster :: ResidentMaterial
  , rendererWhite :: !ResidentTexture
  , rendererUploads :: !VkCommandBuffer
  , rendererQueue :: !FlightQueue
  , rendererGeneration :: !(IORef (Maybe Generation))
  , rendererResize :: !(IORef Bool)
  , rendererAssets :: !(IORef (IntMap.IntMap (IO ())))
  , rendererNextAsset :: !(IORef Int)
  }

withRenderer :: Window -> (Renderer -> IO a) -> IO a
withRenderer window use = withWindowRenderer window $
  withSession window $ \session -> withDevice (Windowed window) session use

-- | Own an independent Vulkan device without an HWND, surface or swapchain.
-- Use the renderer on the calling Haskell thread. Several independent owners
-- can run concurrently. Presentation functions throw 'NoPresentationSurface'.
withOffscreenRenderer :: (Renderer -> IO a) -> IO a
withOffscreenRenderer use = do
  owner <- myThreadId
  withOffscreenSession $ \session -> withDevice (Offscreen owner) session use

withDevice :: Destination -> Session -> (Renderer -> IO a) -> IO a
withDevice destination session use =
  withScope (cleanupAllowed (sessionCleanup session)) $ \scope ->
    bracket (openRenderer scope destination session) closeRenderer use

openRenderer :: Scope -> Destination -> Session -> IO Renderer
openRenderer scope destination session = do
  bindings <- createBindings scope session
  uploads <- createCommands scope session
  white <- own scope (uploadTexture session bindings uploads Nearest
    VK_FORMAT_R8G8B8A8_UNORM 1 1 (BS.replicate 4 255))
    (destroyResidentTexture session bindings)
  Renderer destination <$> newUnique <*> newIORef Healthy <*> pure session <*> pure bindings
    <*> pure scope <*> newIORef IntMap.empty
    <*> newResident scope defaultVertexShader defaultFragmentShader <*> pure white <*> pure uploads
    <*> newFlightQueue scope session bindings <*> newIORef Nothing <*> newIORef False
    <*> newIORef IntMap.empty <*> newIORef 0

closeRenderer :: Renderer -> IO ()
closeRenderer renderer = releaseWhenAllowed gate $ do
  requireOwner renderer
  writeIORef (rendererHealth renderer) Closed
  let finish = discardLostDevice (closeFlightQueue (rendererQueue renderer)) >> retireGeneration renderer
  let destroyAssets = do
        assets <- atomicModifyIORef' (rendererAssets renderer) (\current -> (IntMap.empty, current))
        foldr finally (pure ()) (IntMap.elems assets)
  finish `finally` releaseWhenAllowed gate destroyAssets
  where
    gate = sessionCleanup (rendererSession renderer)

requireOwner :: Renderer -> IO ()
requireOwner renderer = case rendererDestination renderer of
  Windowed window -> assertWindowThread window
  Offscreen owner -> do
    thread <- myThreadId
    unless (owner == thread) (throwIO WrongRendererThread)

retireGeneration :: Renderer -> IO ()
retireGeneration renderer = mask_ $ do
  current <- readIORef (rendererGeneration renderer)
  forM_ current $ \generation -> do
    discardLostDevice (waitSwapchain (rendererSession renderer) (generationSwapchain generation))
    writeIORef (rendererGeneration renderer) Nothing
    closeScope (generationScope generation)

discardLostDevice :: IO () -> IO ()
discardLostDevice action = action `catch` \failure -> case failure of
  VulkanCallFailed _ VK_ERROR_DEVICE_LOST -> pure ()
  _ -> throwIO failure

rendererAdapterName :: Renderer -> String
rendererAdapterName = adapterName . sessionAdapter . rendererSession

requireRenderer :: Renderer -> IO ()
requireRenderer renderer = do
  requireCleanupKnown (sessionCleanup (rendererSession renderer))
  requireOwner renderer
  health <- readIORef (rendererHealth renderer)
  case health of
    Healthy -> pure ()
    Faulted -> throwIO RendererFaulted
    Closed -> throwIO RendererClosed

createMesh :: Renderer -> MeshData -> IO Mesh
createMesh renderer mesh = do
  requireRenderer renderer
  let session = rendererSession renderer
  Mesh <$> track renderer
    (uploadMesh session (rendererUploads renderer) mesh)
    (destroyResidentMesh session)

destroyMesh :: Renderer -> Mesh -> IO ()
destroyMesh renderer (Mesh resource) = release renderer resource

createInstanceTemplate :: Renderer -> [Vec3] -> IO InstanceTemplate
createInstanceTemplate renderer corners = do
  requireRenderer renderer
  let count = length corners
  let finiteCorner (Vec3 x y z) = all finiteFloat [x, y, z]
  unless (validStreamCount count && count `mod` 3 == 0 && all finiteCorner corners) $
    throwIO InvalidInstanceTemplate
  InstanceTemplate <$> createVertexStream renderer count cornerStride (`pokeCorners` corners)

destroyInstanceTemplate :: Renderer -> InstanceTemplate -> IO ()
destroyInstanceTemplate renderer (InstanceTemplate resource) = release renderer resource

createInstances :: Renderer -> [InstanceData] -> IO Instances
createInstances renderer records = do
  requireRenderer renderer
  let count = length records
  unless (validStreamCount count && all finiteInstance records) (throwIO InvalidInstances)
  Instances <$> createVertexStream renderer count instanceStride (`pokeInstances` records)

{-# INLINE finiteInstance #-}
finiteInstance :: InstanceData -> Bool
finiteInstance (InstanceData root parameters _ _) = finite4 root && finite4 parameters
  where
    finite4 (Vec4 x y z w) = finiteFloat x && finiteFloat y && finiteFloat z && finiteFloat w

destroyInstances :: Renderer -> Instances -> IO ()
destroyInstances renderer (Instances resource) = release renderer resource

validStreamCount :: Int -> Bool
validStreamCount count = count > 0 && toInteger count <= toInteger (maxBound :: Word32)

finiteFloat :: Float -> Bool
finiteFloat value = not (isNaN value || isInfinite value)

createVertexStream :: Renderer -> Int -> Int -> (Ptr () -> IO ()) -> IO (Resource ResidentVertexStream)
createVertexStream renderer count stride write =
  track renderer (uploadVertexStream session commands (fromIntegral count) stride write) (destroyVertexStream session)
  where
    session = rendererSession renderer
    commands = rendererUploads renderer

createTextureRGBA8 :: Renderer -> Int -> Int -> BS.ByteString -> IO Texture
createTextureRGBA8 renderer = createTextureRGBA8With renderer Nearest

createTextureRGBA8With :: Renderer -> TextureFilter -> Int -> Int -> BS.ByteString -> IO Texture
createTextureRGBA8With renderer filterMode =
  createUploadedTexture renderer filterMode VK_FORMAT_R8G8B8A8_UNORM 4

-- Tightly packed little-endian IEEE binary32 pixels, in RGBA channel order
-- for RGBA32Float. The same sampler rules apply as for an RGBA8 texture.
createTextureFloat32 :: Renderer -> TextureFilter -> FloatTextureFormat -> Int -> Int -> BS.ByteString -> IO Texture
createTextureFloat32 renderer filterMode textureFormat width height bytes = do
  requireRenderer renderer
  let session = rendererSession renderer
  let (format, pixelSize) = case textureFormat of
        R32Float -> (VK_FORMAT_R32_SFLOAT, 4)
        RGBA32Float -> (VK_FORMAT_R32G32B32A32_SFLOAT, 16)
  let filterFeature = case filterMode of Nearest -> 0; Linear -> VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT
  supported <- supportsFormat (sessionInstanceFns session) (adapterHandle (sessionAdapter session)) format
    (VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT .|. VK_FORMAT_FEATURE_TRANSFER_DST_BIT .|. filterFeature)
  unless supported (throwIO (FloatTextureFormatUnavailable textureFormat))
  createUploadedTexture renderer filterMode format pixelSize width height bytes

createUploadedTexture :: Renderer -> TextureFilter -> Word32 -> Integer -> Int -> Int -> BS.ByteString -> IO Texture
createUploadedTexture renderer filterMode format pixelSize width height bytes = do
  requireRenderer renderer
  let session = rendererSession renderer
  let bindings = rendererBindings renderer
  let commands = rendererUploads renderer
  let maximumDimension = fromIntegral (adapterMaximumImageDimension (sessionAdapter session))
  unless (width > 0 && height > 0 && width <= maximumDimension && height <= maximumDimension &&
      toInteger width * toInteger height * pixelSize == toInteger (BS.length bytes)) $
    throwIO (InvalidTexture width height (BS.length bytes))
  UploadedTexture <$> track renderer
    (uploadTexture session bindings commands filterMode format (fromIntegral width) (fromIntegral height) bytes)
    (destroyResidentTexture session bindings)

uploadTexture :: Session -> Bindings -> VkCommandBuffer -> TextureFilter -> Word32 -> Word32 -> Word32
              -> BS.ByteString -> IO ResidentTexture
uploadTexture session bindings commands filterMode format width height bytes = mask_ $ do
  image <- uploadTextureImage session commands format width height bytes
  describeTexture session bindings filterMode image `onException` destroyImageWithView session image

destroyTexture :: Renderer -> Texture -> IO ()
destroyTexture renderer texture = case texture of
  UploadedTexture resource -> release renderer resource
  ColorTargetTexture _ -> throwIO BorrowedTargetTexture
  DepthTargetTexture _ -> throwIO BorrowedTargetTexture

createRenderTarget :: Renderer -> TargetFormat -> Int -> Int -> IO RenderTarget
createRenderTarget renderer targetFormat width height = do
  requireRenderer renderer
  let session = rendererSession renderer
  let bindings = rendererBindings renderer
  let physical = adapterHandle (sessionAdapter session)
  let fns = sessionInstanceFns session
  let largest = fromIntegral (adapterMaximumImageDimension (sessionAdapter session))
  unless (width > 0 && height > 0 && width <= largest && height <= largest) $
    throwIO (InvalidTargetSize width height)
  let format = case targetFormat of
        RGBA8 -> VK_FORMAT_R8G8B8A8_UNORM
        RGBA16Float -> VK_FORMAT_R16G16B16A16_SFLOAT
  let colorFeatures = VK_FORMAT_FEATURE_TRANSFER_SRC_BIT .|. VK_FORMAT_FEATURE_COLOR_ATTACHMENT_BIT .|. VK_FORMAT_FEATURE_COLOR_ATTACHMENT_BLEND_BIT
        .|. VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT .|. VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT
  let depthFeatures = VK_FORMAT_FEATURE_DEPTH_STENCIL_ATTACHMENT_BIT .|. VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT
  colorSupported <- supportsFormat fns physical format colorFeatures
  depthSupported <- supportsFormat fns physical VK_FORMAT_D32_SFLOAT depthFeatures
  unless (colorSupported && depthSupported) (throwIO (TargetFormatUnavailable targetFormat))
  let w = fromIntegral width
  let h = fromIntegral height
  let acquire = mask_ $ do
        pipelines <- pipelinesFor renderer format
        let attachment pixelFormat usage aspect filterMode = do
              image <- createImageWithView session w h pixelFormat (usage .|. VK_IMAGE_USAGE_SAMPLED_BIT) aspect
              describeTexture session bindings filterMode image `onException` destroyImageWithView session image
        let destroyAttachment = destroyResidentTexture session bindings
        color <- attachment format (VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT .|. VK_IMAGE_USAGE_TRANSFER_SRC_BIT) VK_IMAGE_ASPECT_COLOR_BIT Linear
        depth <- attachment VK_FORMAT_D32_SFLOAT VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT VK_IMAGE_ASPECT_DEPTH_BIT Nearest
          `onException` destroyAttachment color
        ResidentTarget color depth w h format pipelines <$> newIORef Nothing
      destroy target = destroyResidentTexture session bindings (offscreenDepth target)
        `finally` destroyResidentTexture session bindings (offscreenColor target)
  RenderTarget <$> track renderer acquire destroy

destroyRenderTarget :: Renderer -> RenderTarget -> IO ()
destroyRenderTarget renderer (RenderTarget resource) = release renderer resource

renderTargetTexture :: RenderTarget -> Texture
renderTargetTexture = ColorTargetTexture

renderTargetDepth :: RenderTarget -> Texture
renderTargetDepth = DepthTargetTexture

-- A depth replay retains the coverage part of the fragment program even
-- when the colour expression would have been much more expensive.
coverage :: FragmentShader -> FragmentShader
coverage fragment = case fragment of
  FragmentShader _ -> FragmentShader 0
  MaskedFragmentShader discard _ -> MaskedFragmentShader discard 0
  DepthFragmentShader z _ -> DepthFragmentShader z 0
  MaskedDepthFragmentShader discard z _ -> MaskedDepthFragmentShader discard z 0

newResident :: Scope -> VertexShader -> FragmentShader -> IO ResidentMaterial
newResident scope vertex fragment =
  -- Drop the colour expression from the replay closure now, but compile
  -- the variant only on the first actual shadow pass.
  let !replay = coverage fragment
  in ResidentMaterial (compileVertexShader vertex) (compileInstancedVertexShader vertex)
       (compileFragmentShader fragment) (compileFragmentShader replay)
       <$> newIORef IntMap.empty <*> pure scope

createMaterial :: Renderer -> MaterialConfig -> IO Material
createMaterial renderer (MaterialConfig mode vertex fragment) = do
  requireRenderer renderer
  let acquire = do
        scope <- newScope (cleanupAllowed (sessionCleanup (rendererSession renderer)))
        newResident scope vertex fragment
  Material mode WriteColour <$> track renderer acquire (closeScope . residentMaterialScope)

-- | Release an owned material. A borrowed shadow material shares the
-- lifetime of the original handle.
destroyMaterial :: Renderer -> Material -> IO ()
destroyMaterial renderer (Material _ WriteColour resource) = release renderer resource
destroyMaterial renderer (Material _ KeepColour (Resource owner _ _ _)) = do
  requireRenderer renderer
  unless (owner == rendererOwner renderer) (throwIO ForeignResource)
destroyMaterial renderer MeshCaster = requireRenderer renderer

materialPipelineFor :: Renderer -> Word32 -> VertexInput -> PipelineMode -> ColourOutput
                    -> ResidentMaterial -> IO VkPipeline
materialPipelineFor renderer format vertexInput mode colour material = mask_ $ do
  let cacheRef = residentMaterialPipelines material
  cache <- readIORef cacheRef
  case IntMap.lookup key cache of
    Just pipeline -> pure pipeline
    Nothing -> do
      pipeline <- createMaterialPipeline (residentMaterialScope material) (rendererSession renderer)
        (rendererBindings renderer) format mode vertexInput colour materialVertexWords fragment
      modifyIORef' cacheRef (IntMap.insert key pipeline)
      pure pipeline
  where
    key = fromIntegral format * 4 + fromEnum vertexInput * 2 + fromEnum colour
    fragment = case colour of
      WriteColour -> residentFragmentWords material
      KeepColour -> residentCoverageWords material
    materialVertexWords = case vertexInput of
      MeshVertices -> residentVertexWords material
      InstancedCorners -> residentInstancedWords material

track :: Renderer -> IO a -> (a -> IO ()) -> IO (Resource a)
track renderer create destroy = mask_ $ do
  key <- atomicModifyIORef' (rendererNextAsset renderer) (\index -> (index + 1, index))
  createdAt <- latestSubmission (rendererQueue renderer)
  asset <- create
  alive <- newIORef (Just asset)
  let retire = writeIORef alive Nothing >> destroy asset
  modifyIORef' (rendererAssets renderer) (IntMap.insert key retire)
  pure (Resource (rendererOwner renderer) key createdAt alive)

release :: Renderer -> Resource a -> IO ()
release renderer (Resource owner key createdAt alive) = mask_ $ do
  requireRenderer renderer
  unless (owner == rendererOwner renderer) (throwIO ForeignResource)
  action <- atomicModifyIORef' (rendererAssets renderer) $ \assets ->
    (IntMap.delete key assets, IntMap.lookup key assets)
  forM_ action $ \retire -> do
    writeIORef alive Nothing
    retireAfterDraw (rendererQueue renderer) createdAt retire

resolve :: Renderer -> Resource a -> IO a
resolve renderer (Resource owner _ _ alive) = do
  unless (owner == rendererOwner renderer) (throwIO ForeignResource)
  readIORef alive >>= maybe (throwIO ResourceReleased) pure

resolveTexture :: Renderer -> Maybe Texture -> IO ResidentTexture
resolveTexture renderer texture = case texture of
  Nothing -> pure (rendererWhite renderer)
  Just (UploadedTexture resource) -> resolve renderer resource
  Just (ColorTargetTexture (RenderTarget resource)) -> offscreenColor <$> resolve renderer resource
  Just (DepthTargetTexture (RenderTarget resource)) -> offscreenDepth <$> resolve renderer resource

renderFrame :: Renderer -> Frame -> IO FrameStatus
renderFrame renderer = renderPasses renderer []

renderFrameReadback :: Renderer -> Frame -> IO (FrameStatus, Maybe FramePixels)
renderFrameReadback renderer = renderPassesReadback renderer []

renderPasses :: Renderer -> [RenderPass] -> Frame -> IO FrameStatus
renderPasses renderer passes frame = fst <$> render renderer passes frame False

renderPassesReadback :: Renderer -> [RenderPass] -> Frame -> IO (FrameStatus, Maybe FramePixels)
renderPassesReadback renderer passes frame = render renderer passes frame True

-- | Complete the supplied offscreen passes before returning. No acquisition
-- or presentation occurs. Empty input is a no-op, as in the original API.
renderOffscreen :: Renderer -> [RenderPass] -> IO ()
renderOffscreen renderer passes = mask_ $ do
  requireRenderer renderer
  unless (null passes) (submitOffscreen renderer passes >> waitRenderer renderer)

-- | Submit independent of presentation. At most two frames may be outstanding.
-- Later submissions can sample these results without a CPU wait.
submitOffscreen :: Renderer -> [RenderPass] -> IO Word64
submitOffscreen renderer passes = fst <$> submitTargets renderer passes Nothing

-- | Exercise both slots and wait for actual GPU completion. The passes run
-- twice and commit both sets of writes. Supply deterministic warm-up inputs.
prewarmOffscreen :: Renderer -> [RenderPass] -> IO FrameReport
prewarmOffscreen renderer passes = mask_ $ do
  _ <- submitOffscreen renderer passes
  _ <- submitOffscreen renderer passes
  waitRenderer renderer
  rendererLastReport renderer >>= maybe (throwIO (VulkanInvariantViolation "missing warm-up report")) pure

-- | Copy a target's last committed color version, including any writes in
-- this submission. Use an empty pass list to read an already rendered target.
renderOffscreenReadback :: Renderer -> [RenderPass] -> RenderTarget -> IO FramePixels
renderOffscreenReadback renderer passes target =
  submitOffscreenReadback renderer passes target >>= awaitReadback renderer

-- | Submit a capture and return a ticket without waiting for this draw.
-- A later frame may overwrite the target immediately after submission.
submitOffscreenReadback :: Renderer -> [RenderPass] -> RenderTarget -> IO Readback
submitOffscreenReadback renderer passes target = do
  (_, result) <- submitTargets renderer passes (Just target)
  maybe (throwIO (VulkanInvariantViolation "missing capture reservation")) pure result

-- | Check the fence without waiting. A ready result includes the CPU copy.
pollReadback :: Renderer -> Readback -> IO (Maybe FramePixels)
pollReadback renderer ticket = mask_ $ do
  requireTicket renderer ticket
  ready <- completedPixels ticket
  case ready of
    Just _ -> pure ready
    Nothing -> do
      pollThrough (rendererQueue renderer) (readbackSubmission ticket)
      completedPixels ticket

-- | Wait through this submission. The same ticket can be read repeatedly.
awaitReadback :: Renderer -> Readback -> IO FramePixels
awaitReadback renderer ticket = mask_ $ do
  requireTicket renderer ticket
  waitThrough (rendererQueue renderer) (readbackSubmission ticket)
  completedPixels ticket >>= maybe (throwIO (VulkanInvariantViolation "missing completed capture")) pure

requireTicket :: Renderer -> Readback -> IO ()
requireTicket renderer ticket = do
  requireRenderer renderer
  unless (readbackOwner ticket == rendererOwner renderer) (throwIO ForeignResource)

submitTargets :: Renderer -> [RenderPass] -> Maybe RenderTarget -> IO (Word64, Maybe Readback)
submitTargets renderer passes destination = mask_ $ do
  requireRenderer renderer
  let queue = rendererQueue renderer
  flight <- nextSubmission queue
  start <- getMonotonicTimeNSec
  (prepared, _) <- preparePasses renderer flight passes Nothing (maybeToList destination)
  capture <- forM destination $ \(RenderTarget handle) -> do
    target <- resolve renderer handle
    buffer <- captureFor renderer flight (offscreenFormat target) (offscreenWidth target) (offscreenHeight target)
    pure (target, buffer)
  end <- getMonotonicTimeNSec
  let copy = forM_ capture (uncurry (copyTarget renderer flight))
  let pixels = snd <$> capture
  submitting renderer $ do
    stats <- encodePasses renderer flight prepared Nothing copy
    encoded <- getMonotonicTimeNSec
    submitFrame queue flight Nothing pixels (end - start) 0 (encoded - end) stats
    commitTargets prepared
    pure (submissionId flight, captureTicket <$> pixels)

captureFor :: Renderer -> Submission -> Word32 -> Word32 -> Word32 -> IO Capture
captureFor renderer flight = prepareCapture (rendererOwner renderer) (submissionId flight) (frameStaging flight)

-- A partial command recording or a failed submission must not allow another
-- use of a possibly signaled semaphore or a query pool in the wrong phase.
submitting :: Renderer -> IO a -> IO a
submitting renderer action = action `onException` writeIORef (rendererHealth renderer) Faulted

-- | Metrics for the most recently collected submission, windowed or offscreen.
rendererLastMetrics :: Renderer -> IO (Maybe FrameMetrics)
rendererLastMetrics renderer = fmap reportMetrics <$> rendererLastReport renderer

rendererLastReport :: Renderer -> IO (Maybe FrameReport)
rendererLastReport = latestReport . rendererQueue

-- | Collect signaled submissions, then return up to the newest 512 unread
-- reports in order. A gap in 'frameSubmissionIndex' identifies dropped history.
drainReports :: Renderer -> IO [FrameReport]
drainReports renderer = mask_ (requireRenderer renderer >> takeReports (rendererQueue renderer))

-- | Sequence number of the latest successful submission, or zero initially.
rendererLastSubmission :: Renderer -> IO Word64
rendererLastSubmission = latestSubmission . rendererQueue

-- | Wait for all pending graphics work and collect its timestamps and captures.
-- Swapchain presentation has separate completion tracking.
waitRenderer :: Renderer -> IO ()
waitRenderer renderer = mask_ (requireRenderer renderer >> waitAll (rendererQueue renderer))

render :: Renderer -> [RenderPass] -> Frame -> Bool -> IO (FrameStatus, Maybe FramePixels)
render renderer passes frame wantsPixels = mask_ $ do
  requireRenderer renderer
  size <- case rendererDestination renderer of
    Windowed window -> windowFramebufferSize window
    Offscreen _ -> throwIO NoPresentationSurface
  generation <- selectGeneration renderer size
  case generation of
    Nothing -> pure (FrameMinimized, Nothing)
    Just ready -> do
      flight <- nextSubmission (rendererQueue renderer)
      prepareStart <- getMonotonicTimeNSec
      let config = generationConfig ready
      (targetPasses, final) <- preparePasses renderer flight passes (Just (surfaceFormat config, frame)) []
      geometry <- maybe (throwIO (VulkanInvariantViolation "missing final pass")) pure final
      staging <- if wantsPixels then do
          unless (surfaceUsage config .&. VK_IMAGE_USAGE_TRANSFER_SRC_BIT /= 0) (throwIO SurfaceReadbackUnavailable)
          Just <$> captureFor renderer flight (surfaceFormat config) (surfaceWidth config) (surfaceHeight config)
        else pure Nothing
      prepareEnd <- getMonotonicTimeNSec
      submitting renderer $
        renderReady renderer flight ready targetPasses frame geometry staging (prepareEnd - prepareStart)

selectGeneration :: Renderer -> (Int, Int) -> IO (Maybe Generation)
selectGeneration renderer size@(width, height)
  | width <= 0 || height <= 0 = pure Nothing
  | otherwise = do
      current <- readIORef (rendererGeneration renderer)
      dirty <- readIORef (rendererResize renderer)
      case current of
        Just generation | generationRequestedSize generation == size && not dirty -> pure current
        _ -> do
          let session = rendererSession renderer
          config <- surfaceConfig session size
          case config of
            Nothing -> pure Nothing
            Just surface -> do
              forM_ current $ \_ -> waitAll (rendererQueue renderer) >> retireGeneration renderer
              scope <- newScope (cleanupAllowed (sessionCleanup session))
              generation <- openGeneration renderer scope size surface `onException` closeScope scope
              writeIORef (rendererGeneration renderer) (Just generation)
              writeIORef (rendererResize renderer) False
              pure (Just generation)

openGeneration :: Renderer -> Scope -> (Int, Int) -> SurfaceConfig -> IO Generation
openGeneration renderer scope size config = do
  let session = rendererSession renderer
  swapchain <- createSwapchain scope session config
  depth <- makePair $ own scope (createImageWithView session (surfaceWidth config) (surfaceHeight config) VK_FORMAT_D32_SFLOAT
    VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT VK_IMAGE_ASPECT_DEPTH_BIT) (destroyImageWithView session)
  pipelines <- pipelinesFor renderer (surfaceFormat config)
  pure (Generation size config swapchain depth pipelines scope)

pipelinesFor :: Renderer -> Word32 -> IO Pipelines
pipelinesFor renderer format = mask_ $ do
  cache <- readIORef (rendererPipelines renderer)
  case IntMap.lookup key cache of
    Just pipelines -> pure pipelines
    Nothing -> do
      pipelines <- createPipelines (rendererScope renderer) (rendererSession renderer) (rendererBindings renderer) format
      modifyIORef' (rendererPipelines renderer) (IntMap.insert key pipelines)
      pure pipelines
  where
    key = fromIntegral format

data DrawStyle
  = SimpleTexture !ResidentTexture
  | PlainDepth !VkPipeline
  | MaterialDraw !VkPipeline ![ResidentTexture] !Word32

data PreparedWorld
  = PreparedWorld !(NonEmpty ResidentMesh) !DrawStyle !Mat4
  | PreparedInstances !ResidentVertexStream !InstanceSource !DrawStyle !Mat4
  | PreparedField !ResidentMesh !InstanceCount !DrawStyle !Mat4

data InstanceSource = StaticInstances !ResidentVertexStream | FrameInstances !Word64 !Word32

data PreparedOverlay = PreparedOverlay !DrawStyle !(Maybe ClipRect) !Word32 !Word32

data Prepared = Prepared
  ![PreparedWorld] !(Maybe MappedBuffer) ![PreparedOverlay] ![PreparedOverlay] !(Maybe ParameterBuffer) !(Maybe MappedBuffer)

data PreparedTargetPass = PreparedTargetPass !ResidentTarget !TargetPass !Color !Prepared

preparePasses :: Renderer -> Submission -> [RenderPass] -> Maybe (Word32, Frame) -> [RenderTarget]
              -> IO ([PreparedTargetPass], Maybe Prepared)
preparePasses renderer flight passes final copies = do
  targets <- traverse (resolveTarget . passTarget) passes
  readSets <- traverse (traverse resolveTarget . sampledTargets) (map passFrame passes)
  finalReads <- traverse resolveTarget (maybe [] (sampledTargets . snd) final ++ copies)
  let resident = IntMap.fromList (targets ++ concat readSets ++ finalReads)
  existing <- traverse (readIORef . offscreenVersion) resident
  let inputs = zipWith (\(key, _) sampled -> PassInput key (map fst sampled)) targets readSets
  (planned, _) <- either (throwIO . InvalidPass) pure $
    planPasses (IntMap.mapMaybe id existing) inputs (map fst finalReads)
  uniformWrites <- newIORef (0, [])
  streams <- newIORef (0, [])
  let frames = zip (map (offscreenFormat . snd) targets) (map passFrame passes) ++ maybeToList final
  (total, geometry) <- prepareGeometry renderer uniformWrites streams 0 frames
  vertexBuffer <- if total == 0 then pure Nothing else Just <$>
    frameVertices flight (fromIntegral total * fromIntegral vertexStride)
  (uniformSize, uniformData) <- readIORef uniformWrites
  parameters <- if uniformSize == 0
    then pure Nothing
    else Just <$> packParameters flight uniformSize uniformData
  (streamSize, streamData) <- readIORef streams
  instanceBuffer <- if streamSize == 0 then pure Nothing else do
    mapped <- frameInstances flight streamSize
    forM_ streamData $ \(offset, writeRecords) ->
      writeRecords (mappedAddress mapped `plusPtr` fromIntegral offset)
    pure (Just mapped)
  allGeometry <- traverse (pack vertexBuffer parameters instanceBuffer) geometry
  let (offscreen, output) = splitAt (length passes) allGeometry
  presented <- case (final, output) of
    (Nothing, []) -> pure Nothing
    (Just _, [prepared]) -> pure (Just prepared)
    _ -> throwIO (VulkanInvariantViolation "prepared passes do not match frame")
  pure (zipWith3 toPass (zip targets planned) passes offscreen, presented)
  where
    passTarget (RenderPass target _) = target
    passFrame (RenderPass _ frame) = frame
    toPass ((_, target), plan) (RenderPass _ frame) = PreparedTargetPass target plan (frameClear frame)
    resolveTarget (RenderTarget resource@(Resource _ key _ _)) = (,) key <$> resolve renderer resource
    pack buffer parameters instanceBuffer (Geometry world first frame background foreground) = do
      forM_ buffer $ \mapped -> do
        let start = mappedAddress mapped `plusPtr` (fromIntegral first * vertexStride)
        next <- packBatches start (backgroundBatches frame)
        _ <- packBatches next (frameOverlay frame)
        pure ()
      pure (Prepared world buffer background foreground parameters instanceBuffer)
    packBatches ptr [] = pure ptr
    packBatches ptr (batch : rest) = do
      next <- appendVertices ptr (batchVertices batch)
      packBatches next rest

sampledTargets :: Frame -> [RenderTarget]
sampledTargets frame =
  foldr collect [] (concatMap worldTextures (frameWorld frame) ++
    concatMap overlayTextures (backgroundBatches frame ++ frameOverlay frame))
  where
    worldTextures (WorldDraw _ texture _) = maybe [] pure texture
    worldTextures (WorldDrawWith _ _ (ShaderInputs textures _) _) = map snd textures
    worldTextures (WorldMeshes _ texture _) = maybe [] pure texture
    worldTextures (WorldMeshesWith _ _ (ShaderInputs textures _) _) = map snd textures
    worldTextures (WorldInstances _ _ _ (ShaderInputs textures _) _) = map snd textures
    worldTextures (WorldStream _ [] _ _ _) = []
    worldTextures (WorldStream _ _ _ (ShaderInputs textures _) _) = map snd textures
    worldTextures (WorldGenerate _ 0 _ _ _ _) = []
    worldTextures (WorldGenerate _ _ _ _ (ShaderInputs textures _) _) = map snd textures
    worldTextures (WorldField _ count _ (ShaderInputs textures _) _)
      | instanceCountValue count == 0 = []
      | otherwise = map snd textures
    overlayTextures (OverlayBatch texture _) = maybe [] pure texture
    overlayTextures (ClippedOverlay _ texture _) = maybe [] pure texture
    overlayTextures (OverlayBatchWith _ _ (ShaderInputs textures _) _) = map snd textures
    collect (ColorTargetTexture target) rest = target : rest
    collect (DepthTargetTexture target) rest = target : rest
    collect _ rest = rest

backgroundBatches :: Frame -> [OverlayBatch]
backgroundBatches Frame{} = []
backgroundBatches FrameWithBackground{frameBackground = background} = background

type StreamWrites = IORef (Word64, [(Word64, Ptr () -> IO ())])
type UniformWrites = IORef (Word64, [(Word32, [Vec4])])
data Geometry = Geometry ![PreparedWorld] !Word32 !Frame ![PreparedOverlay] ![PreparedOverlay]

prepareGeometry :: Renderer -> UniformWrites -> StreamWrites -> Word32 -> [(Word32, Frame)]
                -> IO (Word32, [Geometry])
prepareGeometry _ _ _ first [] = pure (first, [])
prepareGeometry renderer uniforms streams first ((format, frame) : rest) = do
  let nativeMesh (Mesh resource) = resolve renderer resource
  let simple meshes texture matrix =
        PreparedWorld <$> traverse nativeMesh meshes <*> (SimpleTexture <$> resolveTexture renderer texture) <*> pure matrix
  let material meshes program inputs matrix =
        PreparedWorld <$> traverse nativeMesh meshes
          <*> prepareStyle renderer format uniforms (WorldRole MeshVertices) program inputs <*> pure matrix
  let stream (InstanceTemplate corners) count writer program inputs matrix = do
        unless (validStreamCount count) (throwIO InvalidInstances)
        (offset, pending) <- readIORef streams
        let bytes = fromIntegral count * fromIntegral instanceStride
        when (offset > fromIntegral (maxBound :: Int) - bytes) (throwIO InvalidInstances)
        writeIORef streams (offset + bytes, (offset, writer) : pending)
        PreparedInstances <$> resolve renderer corners <*> pure (FrameInstances offset (fromIntegral count))
          <*> prepareStyle renderer format uniforms (WorldRole InstancedCorners) program inputs <*> pure matrix
  let hasGeometry (WorldStream _ [] _ _ _) = False
      hasGeometry (WorldGenerate _ 0 _ _ _ _) = False
      hasGeometry (WorldField _ count _ _ _) = instanceCountValue count /= 0
      hasGeometry _ = True
  world <- forM (filter hasGeometry (frameWorld frame)) $ \draw -> case draw of
    WorldDraw mesh texture matrix -> simple (mesh :| []) texture matrix
    WorldDrawWith mesh program inputs matrix -> material (mesh :| []) program inputs matrix
    WorldMeshes meshes texture matrix -> simple meshes texture matrix
    WorldMeshesWith meshes program inputs matrix -> material meshes program inputs matrix
    WorldInstances (InstanceTemplate corners) (Instances records) program inputs matrix ->
      PreparedInstances <$> resolve renderer corners <*> (StaticInstances <$> resolve renderer records)
        <*> prepareStyle renderer format uniforms (WorldRole InstancedCorners) program inputs <*> pure matrix
    WorldStream template records program inputs matrix ->
      stream template (length records) (writeList records) program inputs matrix
    GeneratedWorld template count _ writer program inputs matrix ->
      stream template count writer program inputs matrix
    WorldField mesh count program inputs matrix ->
      PreparedField <$> nativeMesh mesh <*> pure count
        <*> prepareStyle renderer format uniforms (WorldRole MeshVertices) program inputs <*> pure matrix
  (afterBackground, underlay) <- prepareOverlay renderer format uniforms first (backgroundBatches frame)
  (afterFrame, groups) <- prepareOverlay renderer format uniforms afterBackground (frameOverlay frame)
  (total, following) <- prepareGeometry renderer uniforms streams afterFrame rest
  pure (total, Geometry world first frame underlay groups : following)

-- Validation and packing share one traversal. A failure modifies only a safe
-- slot's scratch bytes, before any command is recorded or target committed.
writeList :: [InstanceData] -> Ptr () -> IO ()
writeList [] _ = pure ()
writeList (record : rest) ptr = do
  writeRecord ptr record
  writeList rest (ptr `plusPtr` instanceStride)

{-# INLINE writeGenerated #-}
writeGenerated :: Int -> (Int -> InstanceData) -> Ptr () -> IO ()
writeGenerated count generate = go 0
  where
    go !i ptr
      | i == count = pure ()
      | otherwise = do
          writeRecord ptr (generate i)
          go (i+1) (ptr `plusPtr` instanceStride)

{-# INLINE writeRecord #-}
writeRecord :: Ptr () -> InstanceData -> IO ()
writeRecord ptr record
  | finiteInstance record = pokeInstance ptr record
  | otherwise = throwIO InvalidInstances

batchVertices :: OverlayBatch -> [Vertex]
batchVertices batch = case batch of
  OverlayBatch _ values -> values
  ClippedOverlay _ _ values -> values
  OverlayBatchWith _ _ _ values -> values

-- Keep the original batch lists as the packing source and retain only the
-- merged draw ranges. Never reorder transparent draws across a style change.
prepareOverlay :: Renderer -> Word32 -> UniformWrites -> Word32 -> [OverlayBatch] -> IO (Word32, [PreparedOverlay])
prepareOverlay renderer format uniforms = go []
  where
    go !groups !first [] = pure (first, reverse groups)
    go !groups !first (batch : rest) = do
      let count = length (batchVertices batch)
      when (count `mod` 3 /= 0) (throwIO (InvalidOverlayVertexCount count))
      when (count > fromIntegral (maxBound - first)) (throwIO OverlayTooLarge)
      if count == 0 then go groups first rest else do
        let add clip style = go (append style clip first amount groups) (first + amount) rest
            amount = fromIntegral count
            simple clip texture = resolveTexture renderer texture >>= add clip . SimpleTexture
        case batch of
          OverlayBatch texture _ -> simple Nothing texture
          ClippedOverlay rectangle texture _ -> simple (Just rectangle) texture
          OverlayBatchWith clip material inputs _ ->
            prepareStyle renderer format uniforms OverlayRole material inputs >>= add clip
    append (SimpleTexture texture) clip _ count (PreparedOverlay previous@(SimpleTexture other) old start n : rest)
      | residentDescriptor texture == residentDescriptor other && clip == old =
          PreparedOverlay previous old start (n + count) : rest
    append style clip first count groups = PreparedOverlay style clip first count : groups

data DrawRole = WorldRole !VertexInput | OverlayRole

prepareStyle :: Renderer -> Word32 -> UniformWrites -> DrawRole -> Material -> ShaderInputs -> IO DrawStyle
prepareStyle renderer format _ role MeshCaster _ = case role of
  OverlayRole -> throwIO (MaterialRoleMismatch WorldDepth)
  WorldRole input -> PlainDepth <$> materialPipelineFor renderer format input WorldDepth
    KeepColour (rendererCaster renderer)
prepareStyle renderer format writes role (Material mode colour resource) (ShaderInputs textures parameters) = do
  material <- resolve renderer resource
  let isWorld = mode `elem` [WorldDepth, WorldDepthLessOrEqual, WorldAlpha, WorldAdditive]
  let (world, vertexInput) = case role of
        WorldRole input -> (True, input)
        OverlayRole -> (False, MeshVertices)
  unless (isWorld == world) (throwIO (MaterialRoleMismatch mode))
  let bySlot = IntMap.fromList [(fromIntegral (textureSlotIndex slot), texture) | (slot, texture) <- textures]
  unless (IntMap.size bySlot == length textures) (throwIO DuplicateTextureSlot)
  let finite4 (Vec4 x y z w) = all finiteFloat [x, y, z, w]
  unless (length parameters <= fromIntegral uniformSlots && all finite4 parameters) (throwIO InvalidShaderParameters)
  textures' <- traverse (resolveTexture renderer . (`IntMap.lookup` bySlot)) [0..3]
  let boundary = max 1 (adapterUniformAlignment (sessionAdapter (rendererSession renderer)))
  let size = ((fromIntegral uniformBytes + boundary - 1) `div` boundary) * boundary
  (offset, pending) <- readIORef writes
  when (offset + size > fromIntegral (maxBound :: Word32)) (throwIO FrameParameterBufferTooLarge)
  let dynamicOffset = fromIntegral offset
  writeIORef writes (offset + size, (dynamicOffset, parameters) : pending)
  pipeline <- materialPipelineFor renderer format vertexInput mode colour material
  pure (MaterialDraw pipeline textures' dynamicOffset)

packParameters :: Submission -> Word64 -> [(Word32, [Vec4])] -> IO ParameterBuffer
packParameters flight required writes = do
  resource@(ParameterBuffer mapped _) <- frameParameters flight required
  let base = mappedAddress mapped
  fillBytes base 0 (fromIntegral required)
  forM_ writes $ \(start, values) ->
    forM_ (zip [0..] values) $ \(slot, Vec4 x y z w) -> do
      let offset = fromIntegral start + slot * 16
      pokeByteOff base offset x
      pokeByteOff base (offset + 4) y
      pokeByteOff base (offset + 8) z
      pokeByteOff base (offset + 12) w
  pure resource

renderReady :: Renderer -> Submission -> Generation -> [PreparedTargetPass] -> Frame -> Prepared
            -> Maybe Capture -> Word64 -> IO (FrameStatus, Maybe FramePixels)
renderReady renderer flight generation passes frame geometry capture prepareNSec = alloca $ \imageIndex -> do
  acquireStart <- getMonotonicTimeNSec
  acquired <- acquireImage queue flight swapchain acquireBudgetNSec imageIndex
  case acquired of
    VK_TIMEOUT -> pure (FrameDeferred, Nothing)
    VK_NOT_READY -> pure (FrameDeferred, Nothing)
    VK_ERROR_OUT_OF_DATE_KHR -> markResize >> pure (FrameRecreatePending, Nothing)
    _ -> do
      when (acquired /= VK_SUBOPTIMAL_KHR) (vkCheck "vkAcquireNextImageKHR" (pure acquired))
      index <- peek imageIndex
      image <- lookupImage index (swapchainImages swapchain)
      waitPresentation session image
      encodeStart <- getMonotonicTimeNSec
      let screen = (passStats (surfaceWidth config) (surfaceHeight config) geometry,
            encodeFrame renderer flight generation image frame geometry capture)
      stats <- encodePasses renderer flight passes (Just screen) (pure ())
      submitStart <- getMonotonicTimeNSec
      submitFrame queue flight (Just (presentSemaphore image)) capture prepareNSec
        (encodeStart - acquireStart) (submitStart - encodeStart) stats
      commitTargets passes
      presentStart <- getMonotonicTimeNSec
      shown <- present session swapchain image index
      presentEnd <- getMonotonicTimeNSec
      recordPresent flight (presentEnd - presentStart)
      when (acquired == VK_SUBOPTIMAL_KHR || shown == VK_SUBOPTIMAL_KHR || shown == VK_ERROR_OUT_OF_DATE_KHR) markResize
      status <- case shown of
        VK_SUBOPTIMAL_KHR -> pure FramePresented
        VK_ERROR_OUT_OF_DATE_KHR -> pure FrameRecreatePending
        _ -> vkCheck "vkQueuePresentKHR" (pure shown) >> pure FramePresented
      pixels <- traverse (awaitReadback renderer . captureTicket) capture
      pure (status, pixels)
  where
    queue = rendererQueue renderer
    session = rendererSession renderer
    config = generationConfig generation
    swapchain = generationSwapchain generation
    markResize = writeIORef (rendererResize renderer) True
    lookupImage index images = case drop (fromIntegral index) images of
      image : _ -> pure image
      [] -> throwIO (VulkanInvariantViolation "acquired image index is outside its swapchain")

acquireBudgetNSec :: Word64
acquireBudgetNSec = 8000000

commitTargets :: [PreparedTargetPass] -> IO ()
commitTargets = mapM_ $ \(PreparedTargetPass target plan _ _) ->
  case targetOutput plan of ImageVersion _ version -> writeIORef (offscreenVersion target) (Just version)

encodePasses :: Renderer -> Submission -> [PreparedTargetPass] -> Maybe (PassMetrics, IO ())
             -> IO () -> IO [PassMetrics]
encodePasses renderer flight targets final copy = do
  let commands = submissionCommands flight
  let telemetry = submissionMeasures flight
  let passInfo pass@(PreparedTargetPass target _ _ geometry) =
        (passStats (offscreenWidth target) (offscreenHeight target) geometry, drawOffscreen renderer flight pass)
  let passes = map passInfo targets ++ maybeToList final
  recordCommands (rendererSession renderer) commands $ do
    beginMeasures telemetry commands (length passes)
    -- Return the metrics directly. A deferred 'map fst' keeps the partner
    -- draw closures, and hence prepared scene data, alive in saved reports.
    stats <- forM (zip [0..] passes) $ \(index, (!metrics, draw)) -> do
      beginPassMeasure telemetry commands index
      draw
      endPassMeasure telemetry commands index
      pure metrics
    copy
    endMeasures telemetry commands
    pure stats

passStats :: Word32 -> Word32 -> Prepared -> PassMetrics
passStats width height (Prepared world _ background foreground _ _) =
  Foldable.foldl' overlayCount (Foldable.foldl' overlayCount (Foldable.foldl' worldCount initial world) background) foreground
  where
    initial = PassMetrics Nothing 0 0 0 0 (fromIntegral width, fromIntegral height)
    add draws streams instances triangles stats = stats
      { passDrawCalls = passDrawCalls stats + draws
      , passStreams = passStreams stats + streams
      , passInstances = passInstances stats + instances
      , passTriangles = passTriangles stats + triangles
      }
    worldCount stats (PreparedWorld meshes _ _) =
      Foldable.foldl' (\total mesh -> add 1 0 0 (meshTriangles mesh) total) stats meshes
    worldCount stats (PreparedInstances (ResidentVertexStream _ corners) source _ _) =
      let (streams, count) = case source of
            StaticInstances (ResidentVertexStream _ n) -> (0, n)
            FrameInstances _ n -> (1, n)
      in add 1 streams (fromIntegral count) (fromIntegral (corners `div` 3) * fromIntegral count) stats
    worldCount stats (PreparedField mesh count _ _) =
      let instances = instanceCountValue count
      in add 1 0 (fromIntegral instances) (meshTriangles mesh * fromIntegral instances) stats
    meshTriangles mesh = fromIntegral (residentIndexCount mesh `div` 3)
    overlayCount stats (PreparedOverlay _ clip _ count) = case scissor width height clip of
      Nothing -> stats
      Just _ -> add 1 0 0 (fromIntegral count `div` 3) stats

copyTarget :: Renderer -> Submission -> ResidentTarget -> Capture -> IO ()
copyTarget renderer flight target capture = do
  let session = rendererSession renderer
  let commands = submissionCommands flight
  let image = imageHandle (ownedImage (residentTextureImage (offscreenColor target)))
  let use before after = transitionImage session commands image VK_IMAGE_ASPECT_COLOR_BIT (ImageTransition before after)
  use ShaderSampled CopySource
  copyImageToBuffer session commands image (offscreenWidth target) (offscreenHeight target) (captureBuffer capture)
  use CopySource ShaderSampled

encodeFrame :: Renderer -> Submission -> Generation -> PresentImage -> Frame -> Prepared -> Maybe Capture -> IO ()
encodeFrame renderer flight generation image frame geometry capture =
  forM_ (planFrame (maybe False (const True) capture)) encode
  where
    session = rendererSession renderer
    commands = submissionCommands flight
    config = generationConfig generation
    depth = byIndex (generationDepth generation) (submissionId flight)
    encode step = case step of
      TransitionColor use -> transitionImage session commands (presentImage image) VK_IMAGE_ASPECT_COLOR_BIT use
      TransitionDepth use -> transitionImage session commands (imageHandle (ownedImage depth)) VK_IMAGE_ASPECT_DEPTH_BIT use
      DrawGeometry -> drawGeometry renderer commands (surfaceWidth config) (surfaceHeight config)
        (presentView image) (ownedImageView depth) (generationPipelines generation)
        VK_ATTACHMENT_STORE_OP_DONT_CARE (frameClear frame) geometry
      CopyColorToHost -> forM_ capture $ \target ->
        copyImageToBuffer session commands (presentImage image)
          (surfaceWidth config) (surfaceHeight config) (captureBuffer target)

drawOffscreen :: Renderer -> Submission -> PreparedTargetPass -> IO ()
drawOffscreen renderer flight (PreparedTargetPass target plan clear geometry) = do
  let session = rendererSession renderer
  let commands = submissionCommands flight
  let color = residentTextureImage (offscreenColor target)
  let depth = residentTextureImage (offscreenDepth target)
  let use image aspect before after =
        transitionImage session commands (imageHandle (ownedImage image)) aspect (ImageTransition before after)
  let previous = maybe Discarded (const ShaderSampled) (targetPrevious plan)
  use color VK_IMAGE_ASPECT_COLOR_BIT previous ColorTarget
  use depth VK_IMAGE_ASPECT_DEPTH_BIT previous DepthTarget
  drawGeometry renderer commands (offscreenWidth target) (offscreenHeight target)
    (ownedImageView color) (ownedImageView depth) (offscreenPipelines target)
    VK_ATTACHMENT_STORE_OP_STORE clear geometry
  use color VK_IMAGE_ASPECT_COLOR_BIT ColorTarget ShaderSampled
  use depth VK_IMAGE_ASPECT_DEPTH_BIT DepthTarget ShaderSampled

drawGeometry :: Renderer -> VkCommandBuffer -> Word32 -> Word32 -> VkImageView -> VkImageView -> Pipelines -> Word32
             -> Color -> Prepared -> IO ()
drawGeometry renderer commands width height colorView depthView pipelines depthStore clear (Prepared world overlay underlay draws parameters streams) =
  withInfo VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO
    (attachment colorView VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL VK_ATTACHMENT_STORE_OP_STORE (colorFloats clear))
    $ \colorInfo -> withInfo VK_STRUCTURE_TYPE_RENDERING_ATTACHMENT_INFO
      (attachment depthView VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL depthStore [1, 0, 0, 0])
      $ \depthInfo -> withInfo VK_STRUCTURE_TYPE_RENDERING_INFO
        [U32 0, Aggregate fullRect, U32 1, U32 0, U32 1, pointer colorInfo, pointer depthInfo, pointer nullPtr]
        $ \renderInfo -> do
          vkCmdBeginRendering fns commands renderInfo
          withStruct (structure (map F32 [0, 0, fromIntegral width, fromIntegral height, 0, 1])) $ \viewport ->
            vkCmdSetViewport fns commands 0 1 viewport
          drawBatches underlay
          setScissor fullRect
          mapM_ drawWorld world
          drawBatches draws
          vkCmdEndRendering fns commands
  where
    session = rendererSession renderer
    fns = sessionFns session
    bindings = rendererBindings renderer
    fullRect = rect2D 0 0 width height
    setScissor rect = withStruct rect (vkCmdSetScissor fns commands 0 1)
    bindPipeline = vkCmdBindPipeline fns commands VK_PIPELINE_BIND_POINT_GRAPHICS
    drawWorld prepared = case prepared of
      PreparedWorld meshes style matrix -> do
        bindStyle (worldPipeline pipelines) style
        setTransform session bindings commands matrix
        forM_ meshes (drawIndexed 1)
      PreparedInstances (ResidentVertexStream corners cornerCount) source style matrix -> do
        (records, offset, instances) <- case source of
          StaticInstances (ResidentVertexStream resident count) -> pure (resident, 0, count)
          FrameInstances start count -> case streams of
            Just buffer -> pure (mappedBuffer buffer, start, count)
            Nothing -> throwIO (VulkanInvariantViolation "missing frame instance buffer")
        bindStyle (worldPipeline pipelines) style
        setTransform session bindings commands matrix
        withArray [bufferHandle corners, bufferHandle records] $ \buffers ->
          withArray [0, offset] (vkCmdBindVertexBuffers fns commands 0 2 buffers)
        vkCmdDraw fns commands cornerCount instances 0 0
      PreparedField mesh count style matrix -> do
        bindStyle (worldPipeline pipelines) style
        setTransform session bindings commands matrix
        drawIndexed (instanceCountValue count) mesh
    drawIndexed count mesh = do
      bindVertices session commands (meshVertexBuffer mesh)
      vkCmdBindIndexBuffer fns commands (bufferHandle (meshIndexBuffer mesh)) 0 VK_INDEX_TYPE_UINT32
      vkCmdDrawIndexed fns commands (residentIndexCount mesh) count 0 0 0
    bindStyle simple style = case style of
      SimpleTexture texture -> do
        bindPipeline simple
        bindTexture session bindings commands texture
      PlainDepth pipeline -> bindPipeline pipeline
      MaterialDraw pipeline textures offset -> case parameters of
        Nothing -> throwIO (VulkanInvariantViolation "material draw has no parameter buffer")
        Just (ParameterBuffer _ descriptors) -> do
          bindPipeline pipeline
          bindMaterialInputs session bindings commands textures descriptors offset
    drawBatches groups = unless (null groups) $ forM_ overlay $ \buffer -> do
      pixelTransform <- either (throwIO . VulkanInvariantViolation . show) pure
        (pixelMat4 (fromIntegral width) (fromIntegral height))
      setTransform session bindings commands pixelTransform
      bindVertices session commands (mappedBuffer buffer)
      forM_ groups $ \(PreparedOverlay style clip first count) ->
        forM_ (scissor width height clip) $ \rect -> do
          setScissor rect
          bindStyle (overlayPipeline pipelines) style
          vkCmdDraw fns commands count 1 first 0
    attachment view layout store clearValue =
      [pointer view, U32 layout, U32 VK_RESOLVE_MODE_NONE, pointer nullPtr
      , U32 VK_IMAGE_LAYOUT_UNDEFINED, U32 VK_ATTACHMENT_LOAD_OP_CLEAR, U32 store, floats clearValue]
    colorFloats (Color r g b a) = [r, g, b, a]

scissor :: Word32 -> Word32 -> Maybe ClipRect -> Maybe Structure
scissor width height clip = case clip of
  Nothing -> Just (rect2D 0 0 width height)
  Just (ClipRect x y w h)
    | endX > startX && endY > startY ->
        Just (rect2D (fromInteger startX) (fromInteger startY) (fromInteger (endX - startX)) (fromInteger (endY - startY)))
    | otherwise -> Nothing
    where
      startX = max 0 (toInteger x)
      startY = max 0 (toInteger y)
      endX = min (toInteger width) (toInteger x + toInteger w)
      endY = min (toInteger height) (toInteger y + toInteger h)
