{-# LANGUAGE PatternSynonyms #-}

module GameIO.Graphics.Vulkan.Telemetry
  ( FrameMetrics(..)
  , FrameReport(..)
  , PassMetrics(..)
  , Telemetry
  , newTelemetry
  , beginMeasures
  , beginPassMeasure
  , endPassMeasure
  , endMeasures
  , collectReport
  ) where

import Control.Exception (bracketOnError, mask_, throwIO, try)
import Control.Monad (forM, forM_)
import Data.Bits ((.&.), (.|.), bit)
import Data.Int (Int32)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word32, Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peekElemOff, sizeOf)
import GameIO.Graphics.Vulkan.Layout (Field(U32), withInfo)
import GameIO.Graphics.Vulkan.Raw
import GameIO.Graphics.Vulkan.Session
  ( Scope, Session, adapterTimestampBits, adapterTimestampPeriodNSec
  , newHandle, own, sessionAdapter, sessionDevice, sessionFns
  )

data FrameMetrics = FrameMetrics
  { framePrepareNSec :: !Word64
  , frameFenceWaitNSec :: !Word64
  , frameEncodeNSec :: !Word64
  , frameSubmitNSec :: !Word64
  , framePresentCallNSec :: !Word64
  , frameGPUNSec :: !(Maybe Double)
  , frameSubmissionIndex :: !Word64
  } deriving (Eq, Show)

-- | Measurements for a completed graphics submission. The passes are in
-- encoding order. Submission and completion use the host's monotonic clock.
data FrameReport = FrameReport
  { reportMetrics :: !FrameMetrics
  , reportPasses :: ![PassMetrics]
  , reportAcquireNSec :: !Word64
  , reportReadbackNSec :: !(Maybe Word64)
  , reportSubmittedAtNSec :: !Word64
  , reportCompletedAtNSec :: !Word64
  } deriving (Eq, Show)

-- | Submitted draw calls, instance streams, instances and triangles, and the
-- target extent in pixels. GPU intervals may overlap between passes.
data PassMetrics = PassMetrics
  { passGPUNSec :: !(Maybe Double)
  , passDrawCalls :: !Int
  , passStreams :: !Int
  , passInstances :: !Int
  , passTriangles :: !Word64
  , passExtent :: !(Int, Int)
  } deriving (Eq, Show)

data Telemetry
  = NoTimestamps
  | Telemetry !Session !TimestampClock !(IORef (Maybe QueryPool))

data TimestampClock = TimestampClock
  { tickMask :: !Word64
  , nanosecondsPerTick :: !Double
  }

data QueryPool = QueryPool
  { queryHandle :: !VkQueryPool
  , queryPassCapacity :: !Int
  , queryResults :: !(ForeignPtr Word64)
  , queryPhase :: !QueryPhase
  }

data QueryPhase
  = Idle
  | Recording !VkCommandBuffer !Int
  | Recorded !Int

-- | The renderer serializes access and waits for its slot before reusing it
-- or releasing the owning scope.
newTelemetry :: Scope -> Session -> IO Telemetry
newTelemetry scope session
  | bits == 0 || bits > 64 || not (period > 0) || isInfinite period =
      pure NoTimestamps
  | otherwise = do
      pool <- own scope (newIORef Nothing) $ \storage -> do
        current <- readIORef storage
        writeIORef storage Nothing
        forM_ current (destroyQueryPool session . queryHandle)
      pure (Telemetry session (TimestampClock mask (realToFrac period)) pool)
  where
    adapter = sessionAdapter session
    bits = adapterTimestampBits adapter
    period = adapterTimestampPeriodNSec adapter
    mask = if bits == 64 then maxBound else bit (fromIntegral bits) - 1

-- | Start recording measurements outside a rendering instance. The command
-- buffer is recording and any previous submission using this slot has completed.
beginMeasures :: Telemetry -> VkCommandBuffer -> Int -> IO ()
beginMeasures NoTimestamps _ _ = pure ()
beginMeasures (Telemetry session _ storage) commands passCount = mask_ $ do
  let requested = if passCount >= 0 && passCount <= maximumPassCount then passCount else 0
  current <- reserveQueryPool session storage requested
  forM_ current $ \pool -> do
    let measured = min requested (queryPassCapacity pool)
        handle = queryHandle pool
        fns = sessionFns session
    vkCmdResetQueryPool fns commands handle 0 (fromIntegral (queryCount measured))
    vkCmdWriteTimestamp fns commands VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT handle 0
    writeIORef storage (Just pool { queryPhase = Recording commands measured })

-- | Mark the beginning of a zero-based pass. Record each pass's two markers
-- once, outside its rendering instance. No execution barrier is inserted
-- between passes, so individual elapsed intervals can include overlapping work.
beginPassMeasure :: Telemetry -> VkCommandBuffer -> Int -> IO ()
beginPassMeasure = writePassMeasure VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT 0

-- | Mark the end of the same pass.
endPassMeasure :: Telemetry -> VkCommandBuffer -> Int -> IO ()
endPassMeasure = writePassMeasure VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT 1

writePassMeasure :: Word32 -> Word32 -> Telemetry -> VkCommandBuffer -> Int -> IO ()
writePassMeasure _ _ NoTimestamps _ _ = pure ()
writePassMeasure stage marker (Telemetry session _ storage) commands passIndex = do
  current <- readIORef storage
  forM_ current $ \pool -> case queryPhase pool of
    Recording owner measured | owner == commands && passIndex >= 0 && passIndex < measured ->
      vkCmdWriteTimestamp (sessionFns session) commands stage (queryHandle pool)
        (fromIntegral (passQueryStart passIndex) + marker)
    _ -> pure ()

-- | Finish recording the frame's interval after all its GPU work.
endMeasures :: Telemetry -> VkCommandBuffer -> IO ()
endMeasures NoTimestamps _ = pure ()
endMeasures (Telemetry session _ storage) commands = mask_ $ do
  current <- readIORef storage
  forM_ current $ \pool -> case queryPhase pool of
    Recording owner measured | owner == commands -> do
      vkCmdWriteTimestamp (sessionFns session) commands VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT
        (queryHandle pool) 1
      writeIORef storage (Just pool { queryPhase = Recorded measured })
    _ -> pure ()

-- | Collect the matching report once the slot's submission fence has completed.
-- Read the availability of each marker without adding a GPU wait.
collectReport :: Telemetry -> FrameReport -> IO FrameReport
collectReport NoTimestamps report = pure (withoutTimestamps report)
collectReport (Telemetry session clock storage) report = mask_ $ do
  current <- readIORef storage
  case current of
    Just pool | Recorded measured <- queryPhase pool -> do
      writeIORef storage (Just pool { queryPhase = Idle })
      withForeignPtr (queryResults pool) $ \results -> do
        let count = queryCount measured
        status <- vkGetQueryPoolResults (sessionFns session) (sessionDevice session)
          (queryHandle pool) 0 (fromIntegral count) (fromIntegral (count * queryResultStride))
          (castPtr results) (fromIntegral queryResultStride)
          (VK_QUERY_RESULT_64_BIT .|. queryResultWithAvailability)
        case status of
          VK_SUCCESS -> readReport clock results measured report
          VK_NOT_READY -> readReport clock results measured report
          _ | allocationFailure status -> pure (withoutTimestamps report)
            | otherwise -> throwIO (VulkanCallFailed "vkGetQueryPoolResults" status)
    _ -> pure (withoutTimestamps report)

withoutTimestamps :: FrameReport -> FrameReport
withoutTimestamps report = report
  { reportMetrics = (reportMetrics report) { frameGPUNSec = Nothing }
  , reportPasses = map (\pass -> pass { passGPUNSec = Nothing }) (reportPasses report)
  }

readReport :: TimestampClock -> Ptr Word64 -> Int -> FrameReport -> IO FrameReport
readReport clock results measured report = do
  frame <- readPair results 0
  passes <- forM (zip [0..] (reportPasses report)) $ \(index, pass) -> do
    pair <- if index < measured then readPair results (passQueryStart index) else pure Nothing
    let !elapsed = duration (pair >>= insideFrame clock frame)
    pure $! pass { passGPUNSec = elapsed }
  pure report
    { reportMetrics = (reportMetrics report) { frameGPUNSec = duration frame }
    , reportPasses = passes
    }
  where
    -- Reports can outlive the scene. Retain just the numeric duration.
    duration Nothing = Nothing
    duration (Just ticks) = Just $! elapsedNSec clock ticks

readPair :: Ptr Word64 -> Int -> IO (Maybe (Word64, Word64))
readPair results first = do
  start <- readTimestamp results first
  end <- readTimestamp results (first + 1)
  pure ((,) <$> start <*> end)

readTimestamp :: Ptr Word64 -> Int -> IO (Maybe Word64)
readTimestamp results query = do
  let word = queryWords * query
  available <- peekElemOff results (word + 1)
  if available == 0 then pure Nothing else Just <$> peekElemOff results word

-- Timestamp subtraction is modular, including with a 64-bit counter.
-- The measured interval must be shorter than the hardware counter period.
tickDelta :: TimestampClock -> Word64 -> Word64 -> Word64
tickDelta clock start end = (end - start) .&. tickMask clock

elapsedNSec :: TimestampClock -> (Word64, Word64) -> Double
elapsedNSec clock (start, end) =
  fromIntegral (tickDelta clock start end) * nanosecondsPerTick clock

-- When the frame markers are available, reject an out-of-order pass pair
-- instead of interpreting its reversed ticks as a wrap.
insideFrame :: TimestampClock -> Maybe (Word64, Word64) -> (Word64, Word64) -> Maybe (Word64, Word64)
insideFrame clock enclosing pair@(start, end) = case enclosing of
  Just (first, lastTick)
    | tickDelta clock first start > tickDelta clock first end ||
      tickDelta clock first end > tickDelta clock first lastTick -> Nothing
  _ -> Just pair

-- This runs only after the previous slot fence. Register the replacement
-- before destroying the old pool so the scope always owns a live handle.
reserveQueryPool :: Session -> IORef (Maybe QueryPool) -> Int -> IO (Maybe QueryPool)
reserveQueryPool session storage requested = do
  current <- readIORef storage
  case current of
    Just pool | queryPassCapacity pool >= requested -> pure current
    _ -> do
      let grown = max requested (min maximumPassCount (maybe 0 ((2 *) . queryPassCapacity) current))
      reserved <- createQueryPool session grown
      exact <- case reserved of
        Nothing | grown > requested -> createQueryPool session requested
        _ -> pure reserved
      replacement <- case exact of
        Nothing | Nothing <- current, requested > 0 -> createQueryPool session 0
        _ -> pure exact
      case replacement of
        Nothing -> pure current
        Just pool -> do
          writeIORef storage replacement
          forM_ current (destroyQueryPool session . queryHandle)
          pure (Just pool)

createQueryPool :: Session -> Int -> IO (Maybe QueryPool)
createQueryPool session passCapacity = do
  result <- try $ bracketOnError create (destroyQueryPool session) $ \handle -> do
    results <- mallocForeignPtrArray (queryCount passCapacity * queryWords)
    pure (QueryPool handle passCapacity results Idle)
  case result of
    Right pool -> pure (Just pool)
    Left (VulkanCallFailed _ status) | allocationFailure status -> pure Nothing
    Left failure -> throwIO failure
  where
    create = withInfo VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO
      [U32 0, U32 VK_QUERY_TYPE_TIMESTAMP, U32 (fromIntegral (queryCount passCapacity)), U32 0]
      $ \info -> newHandle "vkCreateQueryPool"
        (vkCreateQueryPool (sessionFns session) (sessionDevice session) info nullPtr)

destroyQueryPool :: Session -> VkQueryPool -> IO ()
destroyQueryPool session pool =
  vkDestroyQueryPool (sessionFns session) (sessionDevice session) pool nullPtr

queryCount :: Int -> Int
queryCount passes = frameMarkers + passMarkers * passes

passQueryStart :: Int -> Int
passQueryStart index = queryCount index

frameMarkers, passMarkers :: Int
frameMarkers = 2
passMarkers = 2

maximumPassCount :: Int
maximumPassCount =
  (fromInteger (min vulkanQueryLimit hostQueryLimit) - frameMarkers) `quot` passMarkers
  where
    vulkanQueryLimit = toInteger (maxBound :: Word32)
    hostQueryLimit = toInteger ((maxBound :: Int) `quot` queryResultStride)

queryWords, queryResultStride :: Int
queryWords = 2
queryResultStride = queryWords * sizeOf (0 :: Word64)

-- VkQueryResultFlagBits and VkResult, Vulkan 1.0.
queryResultWithAvailability :: Word32
queryResultWithAvailability = 0x00000004

allocationFailure :: Int32 -> Bool
allocationFailure status = status == outOfHostMemory || status == outOfDeviceMemory
  where
    outOfHostMemory = -1
    outOfDeviceMemory = -2
