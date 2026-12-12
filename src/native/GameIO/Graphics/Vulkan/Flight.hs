{-# LANGUAGE PatternSynonyms #-}

-- The queue is externally synchronized by the renderer owner. A submission
-- owns a slot until its draw fence signals. Presentation owns separate
-- resources attached to swapchain images, even after the draw has finished.
module GameIO.Graphics.Vulkan.Flight
  ( FlightQueue
  , Pair, makePair, byIndex
  , Submission
  , submissionId, submissionWaitNSec, submissionCommands, submissionMeasures
  , ParameterBuffer(..)
  , frameParameters, frameVertices, frameInstances, frameStaging
  , newFlightQueue, nextSubmission, acquireImage, submitFrame, recordPresent
  , latestSubmission, retireAfterDraw, waitThrough, waitAll, pollThrough, closeFlightQueue
  , latestReport, takeReports
  ) where

import Control.Exception (finally, mask_, onException, throwIO)
import Control.Monad (forM_, when)
import Data.Foldable (toList)
import Data.IORef
import qualified Data.Sequence as Seq
import Foreign
import GameIO.Graphics.Vulkan.Pipeline
import GameIO.Graphics.Vulkan.Raw
import GameIO.Graphics.Vulkan.Readback
import GameIO.Graphics.Vulkan.Resources
import GameIO.Graphics.Vulkan.Session
import GameIO.Graphics.Vulkan.Telemetry
import GHC.Clock (getMonotonicTimeNSec)

data Pair a = Pair !a !a

makePair :: IO a -> IO (Pair a)
makePair create = Pair <$> create <*> create

byIndex :: Pair a -> Word64 -> a
byIndex (Pair first second) index = if odd index then first else second

data FlightQueue = FlightQueue
  { queueSession :: !Session
  , slots :: !(Pair Slot)
  , submitted :: !(IORef Word64)
  , mostRecent :: !(IORef (Maybe FrameReport))
  , reports :: !(IORef (Seq.Seq FrameReport))
  }

data ParameterBuffer = ParameterBuffer !MappedBuffer !VkDescriptorSet
data Flight = Flight !FrameReport !(Maybe Capture)
data Slot = Slot
  { commands :: !VkCommandBuffer
  , available :: !VkSemaphore
  , acquireFence :: !VkFence
  , acquiring :: !(IORef Bool)
  , drawFence :: !VkFence
  , measures :: !Telemetry
  , parameters :: !(Word64 -> IO ParameterBuffer)
  , vertices :: !(Word64 -> IO MappedBuffer)
  , instances :: !(Word64 -> IO MappedBuffer)
  , staging :: !(Word64 -> IO MappedBuffer)
  , pending :: !(IORef (Maybe Flight))
  , retirements :: !(IORef [IO ()])
  }

data Submission = Submission
  { submissionId :: !Word64
  , submissionWaitNSec :: !Word64
  , submissionSlot :: !Slot
  }

submissionCommands :: Submission -> VkCommandBuffer
submissionCommands = commands . submissionSlot

submissionMeasures :: Submission -> Telemetry
submissionMeasures = measures . submissionSlot

frameParameters :: Submission -> Word64 -> IO ParameterBuffer
frameParameters = parameters . submissionSlot

frameVertices, frameInstances, frameStaging :: Submission -> Word64 -> IO MappedBuffer
frameVertices = vertices . submissionSlot
frameInstances = instances . submissionSlot
frameStaging = staging . submissionSlot

newFlightQueue :: Scope -> Session -> Bindings -> IO FlightQueue
newFlightQueue scope session bindings = FlightQueue session
  <$> makePair slot <*> newIORef 0 <*> newIORef Nothing <*> newIORef Seq.empty
  where
    device = sessionDevice session
    fns = sessionFns session
    semaphore = own scope (createSemaphore session) (\s -> vkDestroySemaphore fns device s nullPtr)
    fence = own scope (createFence session False) (\f -> vkDestroyFence fns device f nullPtr)
    slot = Slot <$> createCommands scope session <*> semaphore <*> fence <*> newIORef False <*> fence
      <*> newTelemetry scope session
      <*> growing scope parameterCapacity newParameters freeParameters
      <*> mapped VK_BUFFER_USAGE_VERTEX_BUFFER_BIT
      <*> mapped VK_BUFFER_USAGE_VERTEX_BUFFER_BIT
      <*> mapped VK_BUFFER_USAGE_TRANSFER_DST_BIT
      <*> newIORef Nothing <*> own scope (newIORef []) releaseRetired
    mapped usage = growing scope (bufferCapacity . mappedBuffer)
      (\bytes -> createMappedBuffer session bytes usage) (destroyMappedBuffer session)
    parameterCapacity (ParameterBuffer buffer _) = bufferCapacity (mappedBuffer buffer)
    newParameters bytes = do
      buffer <- createMappedBuffer session bytes VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT
      descriptor <- describeParameters session bindings (mappedBuffer buffer)
        `onException` destroyMappedBuffer session buffer
      pure (ParameterBuffer buffer descriptor)
    freeParameters (ParameterBuffer buffer descriptor) =
      freeDescriptor session bindings descriptor `finally` destroyMappedBuffer session buffer

-- A slot is reusable before any reservation is made. Only its current
-- allocation is registered for scope cleanup, including after growth.
growing :: Scope -> (a -> Word64) -> (Word64 -> IO a) -> (a -> IO ()) -> IO (Word64 -> IO a)
growing scope capacity create destroy = do
  cache <- own scope (newIORef Nothing) (\ref -> readIORef ref >>= mapM_ destroy)
  pure $ \required -> mask_ $ do
    current <- readIORef cache
    case current of
      Just resource | capacity resource >= required -> pure resource
      _ -> do
        let nextSize = max required (maybe 65536 ((2 *) . capacity) current)
        replacement <- create nextSize
        writeIORef cache (Just replacement)
        mapM_ destroy current
        pure replacement

latestSubmission :: FlightQueue -> IO Word64
latestSubmission = readIORef . submitted

-- A rejected frame or an acquisition timeout does not advance the ring.
nextSubmission :: FlightQueue -> IO Submission
nextSubmission queue = do
  latest <- latestSubmission queue
  when (latest == maxBound) (throwIO (VulkanInvariantViolation "submission counter exhausted"))
  let index = latest + 1
  let slot = byIndex (slots queue) index
  before <- getMonotonicTimeNSec
  awaitAccess (queueSession queue) slot
  after <- getMonotonicTimeNSec
  collectSlot queue slot
  pure (Submission index (after - before) slot)

acquireImage :: FlightQueue -> Submission -> Swapchain -> Word64 -> Ptr Word32 -> IO Int32
acquireImage queue submission swapchain timeout index = do
  let session = queueSession queue
  let slot = submissionSlot submission
  resetFence session (acquireFence slot)
  result <- acquireNextImage session swapchain timeout (available slot) (acquireFence slot) index
  when (result == VK_SUCCESS || result == VK_SUBOPTIMAL_KHR) (writeIORef (acquiring slot) True)
  pure result

-- Publish a successful submit before presenting, so a presentation failure
-- leaves a real fence for the teardown path to wait on.
submitFrame :: FlightQueue -> Submission -> Maybe VkSemaphore -> Maybe Capture
            -> Word64 -> Word64 -> Word64 -> [PassMetrics] -> IO ()
submitFrame queue submission signal capture prepareNSec acquireNSec encodeNSec passes = mask_ $ do
  let slot = submissionSlot submission
  let session = queueSession queue
  let index = submissionId submission
  start <- getMonotonicTimeNSec
  resetFence session (drawFence slot)
  case signal of
    Nothing -> submit session (commands slot) (drawFence slot) 0 nullPtr nullPtr 0 nullPtr
    Just rendered -> submitDraw session (commands slot) (available slot) rendered (drawFence slot)
  end <- getMonotonicTimeNSec
  let metrics = FrameMetrics prepareNSec (submissionWaitNSec submission) encodeNSec (end - start) 0 Nothing index
  let report = FrameReport metrics passes acquireNSec Nothing end 0
  writeIORef (pending slot) (Just (Flight report capture))
  writeIORef (submitted queue) index

recordPresent :: Submission -> Word64 -> IO ()
recordPresent submission duration = modifyIORef' (pending (submissionSlot submission)) (fmap update)
  where
    update (Flight report capture) =
      let metrics = (reportMetrics report) { framePresentCallNSec = duration }
      in Flight (report { reportMetrics = metrics }) capture

-- Every submitted draw references a subset of the assets that were alive
-- when it was submitted. The latest graphics fence covers earlier submissions
-- on this one queue. A resource created since then cannot be in use.
retireAfterDraw :: FlightQueue -> Word64 -> IO () -> IO ()
retireAfterDraw queue createdAt release = do
  index <- latestSubmission queue
  let slot = byIndex (slots queue) index
  active <- readIORef (pending slot)
  case active of
    Just _ | createdAt < index -> modifyIORef' (retirements slot) (release :)
    _ -> release

releaseRetired :: IORef [IO ()] -> IO ()
releaseRetired ref = do
  actions <- atomicModifyIORef' ref (\xs -> ([], xs))
  foldr finally (pure ()) actions

waitAll :: FlightQueue -> IO ()
waitAll queue = latestSubmission queue >>= waitThrough queue

waitThrough :: FlightQueue -> Word64 -> IO ()
waitThrough queue = visitThrough queue (\slot -> completeSlot queue slot >> pure True)

pollThrough :: FlightQueue -> Word64 -> IO ()
pollThrough queue = visitThrough queue $ \slot -> do
  ready <- signaled (drawFence slot)
  acquired <- readIORef (acquiring slot)
  availableNow <- if acquired then signaled (acquireFence slot) else pure True
  if ready && availableNow
    then writeIORef (acquiring slot) False >> collectSlot queue slot >> pure True
    else pure False
  where
    session = queueSession queue
    signaled fence = with fence $ \one -> do
      result <- vkWaitForFences (sessionFns session) (sessionDevice session) 1 one 1 0
      case result of
        VK_TIMEOUT -> pure False
        _ -> vkCheck "vkWaitForFences(poll)" (pure result) >> pure True

-- Completion must be published in submission order, including when a caller
-- asks for the newer of two outstanding captures first.
visitThrough :: FlightQueue -> (Slot -> IO Bool) -> Word64 -> IO ()
visitThrough queue visit limit = do
  latest <- latestSubmission queue
  let check slot = do
        active <- readIORef (pending slot)
        case active of
          Just (Flight report _) | frameSubmissionIndex (reportMetrics report) <= limit -> visit slot
          _ -> pure True
  proceed <- check (byIndex (slots queue) (latest + 1))
  when proceed (check (byIndex (slots queue) latest) >> pure ())

closeFlightQueue :: FlightQueue -> IO ()
closeFlightQueue queue = do
  let Pair first second = slots queue
  awaitAccess (queueSession queue) first
  awaitAccess (queueSession queue) second
  writeIORef (pending first) Nothing
  writeIORef (pending second) Nothing

completeSlot :: FlightQueue -> Slot -> IO ()
completeSlot queue slot = do
  awaitAccess (queueSession queue) slot
  collectSlot queue slot

-- Closing also waits an acquired-but-never-submitted image. Cleanup cannot
-- depend on allocation of a screenshot or successful decoding of telemetry.
awaitAccess :: Session -> Slot -> IO ()
awaitAccess session slot = do
  acquired <- readIORef (acquiring slot)
  when acquired $ do
    waitFence session WindowSystemOperation (acquireFence slot)
    writeIORef (acquiring slot) False
  active <- readIORef (pending slot)
  forM_ active $ \_ -> waitFence session QueueSubmission (drawFence slot)

collectSlot :: FlightQueue -> Slot -> IO ()
collectSlot queue slot = do
  active <- readIORef (pending slot)
  forM_ active $ \(Flight submittedReport capture) -> do
    observed <- getMonotonicTimeNSec
    copyNSec <- traverse (\copy -> do
      finishCapture copy
      end <- getMonotonicTimeNSec
      pure (end - observed)) capture
    report <- collectReport (measures slot) (submittedReport
      { reportCompletedAtNSec = observed, reportReadbackNSec = copyNSec })
    writeIORef (pending slot) Nothing
    writeIORef (mostRecent queue) (Just report)
    modifyIORef' (reports queue) (appendBounded report)
    releaseRetired (retirements slot)
  where
    appendBounded report history =
      let retained = if Seq.length history < 512 then history else Seq.drop 1 history
      in retained Seq.|> report

latestReport :: FlightQueue -> IO (Maybe FrameReport)
latestReport = readIORef . mostRecent

takeReports :: FlightQueue -> IO [FrameReport]
takeReports queue = do
  latestSubmission queue >>= pollThrough queue
  history <- atomicModifyIORef' (reports queue) (\xs -> (Seq.empty, xs))
  pure (toList history)
