-- | Offscreen recording and measurements for a sequence of scene samples.
module GameIO.Studio.Native
  ( Job(..), Capture(..), RunError(..), runFrames, publishNewFile
  , RunReport(..), FrameMeasurement(..), FrameTiming(..), CaptureOutcome(..)
  , PngFailure(..), PngOperation(..), PngTiming(..), RunSummary(..), PassSummary(..)
  , DurationMetric(..), DurationStats(..), runRecords
  ) where

import Control.Concurrent
  ( Chan, MVar, ThreadId, forkIOWithUnmask, forkOSWithUnmask, killThread, newChan, newEmptyMVar
  , putMVar, readChan, readMVar, rtsSupportsBoundThreads, takeMVar, threadDelay
  , tryPutMVar, tryReadMVar, writeChan
  )
import Control.Exception
  ( Exception, Handler(..), IOException, SomeException, bracket, catches, evaluate
  , mask, onException, throwIO, try, uninterruptibleMask_
  )
import Control.Monad (foldM, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BSU
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int32)
import Data.List (isPrefixOf, sort)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ratio (denominator, numerator)
import Data.Set qualified as Set
import Data.Unique (hashUnique, newUnique)
import Data.Word (Word32, Word64)
import Foreign.C.String (CWString, withCWString)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr, plusPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Graphics
  ( FrameMetrics(..), FramePixels(..), FrameReport(..), PassMetrics(..), Readback
  , Renderer, awaitReadback, drainReports, pollReadback, readbackSubmission, waitRenderer
  )
import GameIO.Graphics.Compositor (Compositor, Picture, submitPhotograph, submitPicture)
import GameIO.Image (ImageError, encodePng, rgbaImage)
import GameIO.Studio (Value(..))
import System.Directory (canonicalizePath, doesDirectoryExist, makeAbsolute, removeFile)
import System.FilePath ((</>), normalise)
import System.IO.Error (ioeGetErrorString, ioeGetLocation)

-- | Frame number, view slug, exact scene time in seconds and the picture.
-- The frame number is nonnegative and each frame/view pair is unique. Slugs
-- are at most 128 lowercase ASCII letters, digits and interior hyphens.
data Job k = Job !Int !String !Rational (Picture k)

-- | 'Benchmark' submits without waiting for each picture. 'Lockstep' waits
-- for each fence. 'Archive' waits for space to save every image. 'Realtime'
-- releases each sample at its scene time relative to the first sample and
-- drops an image when there is no capture slot. Both capture modes take an
-- existing output directory and publish one PNG per saved frame/view pair.
data Capture = Benchmark | Lockstep | Archive FilePath | Realtime FilePath
  deriving (Eq, Show)

data RunError
  = InvalidExtent !(Int, Int)
  | NegativeFrameNumber !Int
  | InvalidViewSlug !String
  | DuplicateFrameView !Int !String
  | SceneTimeReversed !Rational !Rational
  | RealtimeSpanTooLong !Rational
  | InvalidCaptureDirectory !FilePath
  | CaptureDirectoryIOError !FilePath !String
  | SubmissionSerialReversed !Word64 !Word64
  | MissingPngResult !Word64
  | PngWriterStopped
  deriving (Eq, Show)

instance Exception RunError

data PngFailure
  = InvalidPngPixels !ImageError
  | PngDestinationExists
  | PngFileError !PngOperation !Word32
  | PngInvalidWriteCount !Int !Int
  deriving (Eq, Show)

instance Exception PngFailure

data PngOperation = OpenTemporary | WriteTemporary | CloseTemporary | PublishPng
  deriving (Eq, Show)

data PngTiming = PngTiming
  { pngQueueNSec :: !Word64
  , pngEncodeNSec :: !Word64
  , pngWriteNSec :: !Word64
  , pngBytes :: !Int
  } deriving (Eq, Show)

-- | Paths are relative to the capture directory. A dropped image still has
-- a graphics submission. A failed image carries the reason from the writer.
data CaptureOutcome
  = CaptureDisabled
  | CaptureWritten !FilePath !PngTiming
  | CaptureDropped !FilePath
  | CaptureFailed !FilePath !PngFailure
  deriving (Eq, Show)

-- | Host timestamps are relative to 'runOriginNSec'. The pacing release and
-- next release are shared by all views taken at a given scene time. The fence
-- timestamp is when the host observed it signaled, which can lag the GPU.
data FrameTiming = FrameTiming
  { scheduledAtNSec :: !(Maybe Word64)
  , nextScheduledAtNSec :: !(Maybe Word64)
  , cpuStartedAtNSec :: !Word64
  , cpuReturnedAtNSec :: !Word64
  , lockstepReturnedAtNSec :: !(Maybe Word64)
  , cpuStartIntervalNSec :: !(Maybe Word64)
  , submittedAtNSec :: !(Maybe Word64)
  , submissionIntervalNSec :: !(Maybe Word64)
  , fenceObservedAtNSec :: !(Maybe Word64)
  , fenceObservedIntervalNSec :: !(Maybe Word64)
  , startLatenessNSec :: !(Maybe Word64)
  , submitPastNextNSec :: !(Maybe Word64)
  , fenceObservedPastNextNSec :: !(Maybe Word64)
  } deriving (Eq, Show)

data FrameMeasurement = FrameMeasurement
  { measuredFrame :: !Int
  , measuredView :: !String
  , measuredSceneTime :: !Rational
  , measuredSerial :: !Word64
  , measuredTiming :: !FrameTiming
  , measuredRender :: !(Maybe FrameReport)
  , measuredCapture :: !CaptureOutcome
  } deriving (Eq, Show)

-- | All durations are in nanoseconds. Percentiles use the nearest rank.
data DurationStats = DurationStats
  { durationCount :: !Int
  , durationMeanNSec :: !Double
  , durationP95NSec :: !Double
  , durationP99NSec :: !Double
  , durationMaxNSec :: !Double
  } deriving (Eq, Show)

data DurationMetric
  = CpuStartInterval | SubmissionInterval | FenceObservedInterval
  | CpuCall | CpuPrepare | CpuFenceWait | CpuEncode | CpuSubmit | CpuAcquire
  | CpuPresentCall | CpuReadback | LockstepWait | GpuFrame | CpuStartToFenceObserved
  | SubmitToFenceObserved | StartLateness | SubmitPastNext | FenceObservedPastNext
  | PngQueue | PngEncode | PngWrite
  deriving (Eq, Show, Enum, Bounded)

-- | GPU pass statistics by view, encoding position and target dimensions.
-- As pass intervals can overlap, use 'GpuFrame' for the whole GPU interval.
data PassSummary = PassSummary
  { summaryPassView :: !String
  , summaryPassIndex :: !Int
  , summaryPassExtent :: !(Int, Int)
  , summaryPassCount :: !Int
  , summaryPassGpu :: !(Maybe DurationStats)
  } deriving (Eq, Show)

-- | Render elapsed ends at the final graphics wait and includes earlier
-- pacing and admission delays. Total elapsed also includes the writer drain.
data RunSummary = RunSummary
  { summaryJobs :: !Int
  , summaryMissingRenderReports :: !Int
  , summaryImagesWritten :: !Int
  , summaryImagesDropped :: !Int
  , summaryImagesFailed :: !Int
  , summaryStartsLate :: !Int
  , summarySubmissionsPastNext :: !Int
  , summaryFencesObservedPastNext :: !Int
  , summaryRenderElapsedNSec :: !Word64
  , summaryElapsedNSec :: !Word64
  , summaryRenderJobsPerSecond :: !(Maybe Double)
  , summaryJobsPerSecond :: !(Maybe Double)
  , summaryDurations :: ![(DurationMetric, Maybe DurationStats)]
  , summaryPasses :: ![PassSummary]
  } deriving (Eq, Show)

data RunReport = RunReport
  { runCapture :: !Capture
  , runExtent :: !(Int, Int)
  , runOriginNSec :: !Word64
  , runClockCalibration :: !(Maybe DurationStats)
  , runMeasurements :: ![FrameMeasurement]
  , runSummary :: !RunSummary
  } deriving (Eq, Show)

data Execution = DrawAsync | DrawLockstep | SaveEvery !Writer | SavePaced !Writer

data Deadline = Deadline !(Maybe Word64) !(Maybe Word64)

data Submission = Submission
  { submissionFrame :: !Int
  , submissionView :: !String
  , submissionSceneTime :: !Rational
  , submissionSerial :: !Word64
  , submissionDeadline :: !Deadline
  , submissionStart :: !Word64
  , submissionReturn :: !Word64
  , submissionLockstepReturn :: !(Maybe Word64)
  , submissionCapture :: !CaptureOutcomeOrPending
  }

data CaptureOutcomeOrPending = Outcome !CaptureOutcome | Pending
data PendingReadback = PendingReadback !FilePath !Readback
data RunState = RunState ![Submission] !(Map.Map Word64 FrameReport) ![PendingReadback] !Int

-- The renderer retains 512 unread reports. Batch polling in the throughput
-- run without approaching that bound. Per-frame polling in capture modes
-- also lets the encoder receive completed readbacks promptly.
reportInterval :: Execution -> Int
reportInterval DrawAsync = 128
reportInterval _ = 1

-- | Use the same renderer as the compositor, on its owning thread. All job
-- keys and scene times are checked before rendering. Validation, prior work
-- and clock calibration are outside the timed run. Graphics errors propagate
-- from the renderer. Expected per-image I/O failures appear in the report.
runFrames :: (Ord k, Show k) => Renderer -> Compositor -> (Int, Int)
          -> Capture -> [Job k] -> IO RunReport
runFrames renderer compositor extent@(width, height) capture jobs = do
  when (width <= 0 || height <= 0) (throwIO (InvalidExtent extent))
  sceneSpan <- either throwIO pure (validateJobs jobs)
  waitRenderer renderer
  void (drainReports renderer)
  calibration <- calibrateClock
  case capture of
    Benchmark -> run calibration sceneSpan DrawAsync
    Lockstep -> run calibration sceneSpan DrawLockstep
    Archive path -> withWriter path (run calibration sceneSpan . SaveEvery)
    Realtime path -> withWriter path (run calibration sceneSpan . SavePaced)
  where
    run calibration sceneSpan execution = do
      origin <- getMonotonicTimeNSec
      -- A lazy origin would retain the head of the job list, including
      -- each rendered picture, even in modes that never consult its time.
      let !sceneOrigin = case jobs of
            Job _ _ time _ : _ -> time
            [] -> 0
      case execution of
        SavePaced _ -> when (offsetNSec sceneSpan > toInteger (maxBound - origin))
          (throwIO (RealtimeSpanTooLong sceneSpan))
        _ -> pure ()
      RunState submitted reports pending _ <- runBatches origin sceneOrigin execution
        (RunState [] Map.empty [] (reportInterval execution)) jobs
      waitRenderer renderer
      renderEnd <- getMonotonicTimeNSec
      allReports <- collectReports renderer reports
      images <- case execution of
        SaveEvery writer -> finishImages renderer writer pending
        SavePaced writer -> finishImages renderer writer pending
        _ -> pure Map.empty
      end <- getMonotonicTimeNSec
      measurements <- measureFrames origin allReports images (reverse submitted)
      let summary = summarizeRun (renderEnd - origin) (end - origin) measurements
      pure (RunReport capture extent origin calibration measurements summary)

    runBatches _ _ _ !state [] = pure state
    runBatches origin sceneOrigin execution !state (job@(Job _ _ time _) : rest) = do
      let (sameTime, later) = span (\(Job _ _ t _) -> t == time) rest
          deadline = case execution of
            SavePaced _ -> Deadline (Just (relative time)) (nextRelease later)
            _ -> Deadline Nothing Nothing
          relative = fromInteger . offsetNSec . subtract sceneOrigin
          nextRelease (Job _ _ t _ : _) = Just (relative t)
          nextRelease [] = Nothing
      next <- foldM (runJob origin execution deadline) state (job : sameTime)
      runBatches origin sceneOrigin execution next later

    runJob origin execution deadline@(Deadline release _) (RunState earlier reports pending untilDrain)
      (Job frame view time picture) = do
      let file = imageName frame view
      (admitted, remaining) <- case execution of
        SaveEvery writer -> do
          available <- pollImages renderer writer pending >>= waitForSlot renderer writer
          pure (True, available)
        SavePaced writer -> do
          ready <- pace renderer writer (origin + fromMaybe 0 release) pending
          available <- claimSlot writer
          pure (available, ready)
        _ -> pure (False, pending)
      started <- getMonotonicTimeNSec
      (serial, result, tickets) <- if admitted
        then do
          ticket <- submitPhotograph compositor extent picture
          pure (readbackSubmission ticket, Pending,
                remaining ++ [PendingReadback file ticket])
        else do
          serial <- submitPicture compositor extent picture
          let outcome = case execution of
                SavePaced _ -> CaptureDropped file
                _ -> CaptureDisabled
          pure (serial, Outcome outcome, remaining)
      returned <- getMonotonicTimeNSec
      lockstep <- case execution of
        DrawLockstep -> waitRenderer renderer >> Just <$> getMonotonicTimeNSec
        _ -> pure Nothing
      case earlier of
        previous : _ | submissionSerial previous >= serial ->
          throwIO (SubmissionSerialReversed (submissionSerial previous) serial)
        _ -> pure ()
      let submission = Submission frame view time serial deadline started returned lockstep result
      if untilDrain == 1
        then do
          observed <- collectReports renderer reports
          pure (RunState (submission : earlier) observed tickets (reportInterval execution))
        else pure (RunState (submission : earlier) reports tickets (untilDrain - 1))

offsetNSec :: Rational -> Integer
offsetNSec seconds = ceiling (seconds * 1000000000)

validateJobs :: [Job k] -> Either RunError Rational
validateJobs [] = Right 0
validateJobs jobs@(Job _ _ first _ : _) = go Set.empty first jobs
  where
    go _ previous [] = Right (previous - first)
    go !seen previous (Job frame view time _ : rest)
      | frame < 0 = Left (NegativeFrameNumber frame)
      | not (validView view) = Left (InvalidViewSlug view)
      | Set.member (frame, view) seen = Left (DuplicateFrameView frame view)
      | time < previous = Left (SceneTimeReversed previous time)
      | otherwise = go (Set.insert (frame, view) seen) time rest

-- Windows device names are harmless here because the slug follows a decimal
-- frame number and a dash. No slug can add another path component.
validView :: String -> Bool
validView slug = length (take 129 slug) <= 128 && case (slug, reverse slug) of
  (first : _, end : _) -> token first && token end && all character slug
  _ -> False
  where
    token c = ('a' <= c && c <= 'z') || ('0' <= c && c <= '9')
    character c = token c || c == '-'

imageName :: Int -> String -> FilePath
imageName frame view = replicate (8 - length digits) '0' ++ digits ++ "-" ++ view ++ ".png"
  where digits = show frame

reportSerial :: FrameReport -> Word64
reportSerial = frameSubmissionIndex . reportMetrics

insertReport :: Map.Map Word64 FrameReport -> FrameReport -> Map.Map Word64 FrameReport
insertReport reports report = Map.insert (reportSerial report) report reports

collectReports :: Renderer -> Map.Map Word64 FrameReport -> IO (Map.Map Word64 FrameReport)
collectReports renderer reports = List.foldl' insertReport reports <$> drainReports renderer

data WriteRequest = WritePng !FilePath !Word64 !Word64 !FramePixels | FinishWriter

data Writer = Writer
  { writerQueue :: !(Chan WriteRequest)
  , writerInUse :: !(IORef Int)
  , writerChanged :: !(MVar ())
  , writerDone :: !(MVar (Either SomeException (Map.Map Word64 CaptureOutcome)))
  , writerThread :: !ThreadId
  }

-- A slot covers the complete lifetime from GPU submission through publication.
-- The channel can therefore contain at most two images even if the disk stalls.
imageSlots :: Int
imageSlots = 2

withWriter :: FilePath -> (Writer -> IO a) -> IO a
withWriter path use = do
  when (null path || '\0' `elem` path) (throwIO (InvalidCaptureDirectory path))
  directory <- (do
    absolute <- canonicalizePath path
    exists <- doesDirectoryExist absolute
    unless exists (throwIO (InvalidCaptureDirectory path))
    pure absolute) `catches`
      [Handler $ \(err :: IOException) -> throwIO (CaptureDirectoryIOError path (describeIOError err))]
  bracket (startWriter directory) stopWriter use

startWriter :: FilePath -> IO Writer
startWriter directory = do
  queue <- newChan
  inUse <- newIORef 0
  changed <- newEmptyMVar
  done <- newEmptyMVar
  let work !results = do
        request <- readChan queue
        case request of
          FinishWriter -> pure results
          WritePng file serial queuedAt pixels -> do
            result <- writePng directory file queuedAt pixels
            let !updated = Map.insert serial result results
            atomicModifyIORef' inUse (\count -> (count - 1, ()))
            void (tryPutMVar changed ())
            work updated
  let fork = if rtsSupportsBoundThreads then forkOSWithUnmask else forkIOWithUnmask
  worker <- fork $ \unmask -> do
    result <- try (unmask (work Map.empty))
    putMVar done result
    void (tryPutMVar changed ())
  pure (Writer queue inUse changed done worker)

stopWriter :: Writer -> IO ()
stopWriter writer = uninterruptibleMask_ $ do
  killThread (writerThread writer)
  void (readMVar (writerDone writer))

claimSlot :: Writer -> IO Bool
claimSlot writer = do
  ended <- tryReadMVar (writerDone writer)
  case ended of
    Just (Left err) -> throwIO err
    Just (Right _) -> throwIO PngWriterStopped
    Nothing -> atomicModifyIORef' (writerInUse writer) $ \count ->
      if count < imageSlots then (count + 1, True) else (count, False)

queueImage :: Writer -> FilePath -> Readback -> FramePixels -> IO ()
queueImage writer file ticket pixels = do
  queuedAt <- getMonotonicTimeNSec
  writeChan (writerQueue writer) (WritePng file (readbackSubmission ticket) queuedAt pixels)

pollImages :: Renderer -> Writer -> [PendingReadback] -> IO [PendingReadback]
pollImages renderer writer = fmap catMaybes . traverse poll
  where
    poll pending@(PendingReadback file ticket) = do
      pixels <- pollReadback renderer ticket
      case pixels of
        Just ready -> queueImage writer file ticket ready >> pure Nothing
        Nothing -> pure (Just pending)

awaitImage :: Renderer -> Writer -> PendingReadback -> IO ()
awaitImage renderer writer (PendingReadback file ticket) =
  awaitReadback renderer ticket >>= queueImage writer file ticket

waitForSlot :: Renderer -> Writer -> [PendingReadback] -> IO [PendingReadback]
waitForSlot renderer writer pending = do
  available <- claimSlot writer
  if available then pure pending else case pending of
    oldest : later -> awaitImage renderer writer oldest >> waitForSlot renderer writer later
    [] -> takeMVar (writerChanged writer) >> waitForSlot renderer writer []

pace :: Renderer -> Writer -> Word64 -> [PendingReadback] -> IO [PendingReadback]
pace renderer writer deadline pending = do
  remaining <- pollImages renderer writer pending
  now <- getMonotonicTimeNSec
  if now >= deadline then pure remaining else do
    -- Readbacks may complete between samples. Check them while there is time
    -- to get the encoder started, without making the renderer wait for a fence.
    let left = deadline - now
        budget = if null remaining then 60000000000 else 1000000
        micros = 1 + (min left budget - 1) `quot` 1000
    threadDelay (fromIntegral micros)
    pace renderer writer deadline remaining

finishImages :: Renderer -> Writer -> [PendingReadback] -> IO (Map.Map Word64 CaptureOutcome)
finishImages renderer writer pending = do
  mapM_ (awaitImage renderer writer) pending
  writeChan (writerQueue writer) FinishWriter
  readMVar (writerDone writer) >>= either throwIO pure

writePng :: FilePath -> FilePath -> Word64 -> FramePixels -> IO CaptureOutcome
writePng directory file queuedAt pixels =
  case rgbaImage (pixelWidth pixels) (pixelHeight pixels) (pixelRGBA8 pixels) of
    Left err -> pure (CaptureFailed file (InvalidPngPixels err))
    Right image -> do
      started <- getMonotonicTimeNSec
      encoded <- evaluate (encodePng image)
      writing <- getMonotonicTimeNSec
      result <- try @PngFailure (savePng directory file encoded)
      ended <- getMonotonicTimeNSec
      pure $ case result of
        Left err -> CaptureFailed file err
        Right () -> CaptureWritten file
          (PngTiming (started - queuedAt) (writing - started) (ended - writing) (BS.length encoded))

-- CreateFileW keeps the staging path in UTF-16 and supports directories past
-- MAX_PATH. Every handle closes before publication, and failures clean up only
-- the temporary file owned by this writer.
savePng :: FilePath -> FilePath -> BS.ByteString -> IO ()
savePng directory file bytes = mask $ \restore -> do
  (temporary, handle) <- openTemporary directory
  let writeAndPublish = do
        restore (writeTemporary handle bytes) `onException` void (closeHandle handle)
        closed <- closeHandle handle
        when (closed == 0) (getLastError >>= throwIO . PngFileError CloseTemporary)
        publishPng temporary (nativePath (directory </> file))
  writeAndPublish `onException` void (try @IOException (removeFile temporary))

openTemporary :: FilePath -> IO (FilePath, Ptr ())
openTemporary directory = do
  now <- getMonotonicTimeNSec
  token <- hashUnique <$> newUnique
  let temporary = nativePath (directory </> (".capture-" ++ show now ++ "-" ++ show token ++ ".tmp"))
      genericWrite = 0x40000000
      createNew = 1
      normalFile = 0x80
  opened <- withCWString temporary $ \name -> do
    handle <- createFile name genericWrite 0 nullPtr createNew normalFile nullPtr
    if handle == intPtrToPtr (-1) then Left <$> getLastError else pure (Right handle)
  case opened of
    Right handle -> pure (temporary, handle)
    Left code | alreadyExists code -> openTemporary directory
              | otherwise -> throwIO (PngFileError OpenTemporary code)

writeTemporary :: Ptr () -> BS.ByteString -> IO ()
writeTemporary handle bytes = BSU.unsafeUseAsCStringLen bytes $ \(initial, lengthBytes) ->
  alloca $ \written ->
    let loop source remaining
          | remaining == 0 = pure ()
          | otherwise = do
              let chunk = min remaining (1024 * 1024)
              success <- writeFileNative handle (castPtr source) (fromIntegral chunk) written nullPtr
              when (success == 0) (getLastError >>= throwIO . PngFileError WriteTemporary)
              count <- fromIntegral <$> peek written
              when (count == 0 || count > chunk) (throwIO (PngInvalidWriteCount chunk count))
              loop (source `plusPtr` count) (remaining - count)
    in loop initial lengthBytes

-- | Move a closed, temporary file to a new name on its own volume. The
-- destination is reserved by the move itself. Failure raises an IOException
-- and leaves cleanup of the temporary file to the caller.
publishNewFile :: FilePath -> FilePath -> IO ()
publishNewFile temporary destination = do
  from <- nativePath <$> makeAbsolute temporary
  to <- nativePath <$> makeAbsolute destination
  result <- try @PngFailure (publishPng from to)
  case result of
    Right () -> pure ()
    Left PngDestinationExists -> ioError (userError ("Output already exists: " ++ destination))
    Left failure -> ioError (userError ("Could not publish " ++ destination ++ " (" ++ show failure ++ ")"))

-- MoveFileExW without replace or copy flags publishes on the same volume and
-- fails if another process created the destination. The temporary file is
-- already closed. Keep GetLastError on the OS thread that performed the move.
publishPng :: FilePath -> FilePath -> IO ()
publishPng source destination =
  withCWString source $ \from -> withCWString destination $ \to -> do
    moved <- moveFileEx from to 0
    when (moved == 0) $ do
      code <- getLastError
      throwIO (if alreadyExists code then PngDestinationExists else PngFileError PublishPng code)

alreadyExists :: Word32 -> Bool
alreadyExists code = code == 80 || code == 183

nativePath :: FilePath -> FilePath
nativePath file
  | "\\\\?\\" `isPrefixOf` path = path
  | "\\\\" `isPrefixOf` path = "\\\\?\\UNC\\" ++ drop 2 path
  | otherwise = "\\\\?\\" ++ path
  where path = normalise file

describeIOError :: IOException -> String
describeIOError err = ioeGetLocation err ++ " (" ++ ioeGetErrorString err ++ ")"

foreign import ccall unsafe "MoveFileExW" moveFileEx :: CWString -> CWString -> Word32 -> IO Int32
foreign import ccall unsafe "GetLastError" getLastError :: IO Word32
foreign import ccall unsafe "CreateFileW" createFile
  :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall safe "WriteFile" writeFileNative
  :: Ptr () -> Ptr () -> Word32 -> Ptr Word32 -> Ptr () -> IO Int32
foreign import ccall unsafe "CloseHandle" closeHandle :: Ptr () -> IO Int32

measureFrames :: Word64 -> Map.Map Word64 FrameReport -> Map.Map Word64 CaptureOutcome
              -> [Submission] -> IO [FrameMeasurement]
measureFrames origin reports results = go Nothing []
  where
    go _ measured [] = pure (reverse measured)
    go previous !measured (submitted : later) = do
      let serial = submissionSerial submitted
          render = Map.lookup serial reports
          priorRender = previous >>= (`Map.lookup` reports) . submissionSerial
          Deadline release next = submissionDeadline submitted
          cpuStarted = submissionStart submitted - origin
          cpuReturned = submissionReturn submitted - origin
          gpuSubmitted = subtract origin . reportSubmittedAtNSec <$> render
          fenceObserved = subtract origin . reportCompletedAtNSec <$> render
          elapsed field = subtract origin . field
          timing = FrameTiming
            { scheduledAtNSec = release
            , nextScheduledAtNSec = next
            , cpuStartedAtNSec = cpuStarted
            , cpuReturnedAtNSec = cpuReturned
            , lockstepReturnedAtNSec = subtract origin <$> submissionLockstepReturn submitted
            , cpuStartIntervalNSec = previous >>= \p -> difference (submissionStart p - origin) cpuStarted
            , submittedAtNSec = gpuSubmitted
            , submissionIntervalNSec = interval (elapsed reportSubmittedAtNSec <$> priorRender) gpuSubmitted
            , fenceObservedAtNSec = fenceObserved
            , fenceObservedIntervalNSec = interval (elapsed reportCompletedAtNSec <$> priorRender) fenceObserved
            , startLatenessNSec = late release (Just cpuStarted)
            , submitPastNextNSec = late next gpuSubmitted
            , fenceObservedPastNextNSec = late next fenceObserved
            }
      capture <- case submissionCapture submitted of
        Outcome outcome -> pure outcome
        Pending -> maybe (throwIO (MissingPngResult serial)) pure (Map.lookup serial results)
      let !frame = FrameMeasurement (submissionFrame submitted) (submissionView submitted)
            (submissionSceneTime submitted) serial timing render capture
      go (Just submitted) (frame : measured) later

    interval start end = start >>= \a -> end >>= difference a
    late start end = (\a b -> if b > a then b - a else 0) <$> start <*> end

difference :: Word64 -> Word64 -> Maybe Word64
difference start end
  | end >= start = Just (end - start)
  | otherwise = Nothing

calibrateClock :: IO (Maybe DurationStats)
calibrateClock = durationStats <$> traverse (const pair) [1 .. 256 :: Int]
  where
    pair = do
      first <- getMonotonicTimeNSec
      second <- getMonotonicTimeNSec
      pure (fromIntegral (second - first))

durationStats :: [Double] -> Maybe DurationStats
durationStats [] = Nothing
durationStats xs@(first : _) = Just (DurationStats count average (rank 95) (rank 99) (rank 100))
  where
    count = length xs
    average = List.foldl' (+) 0 xs / fromIntegral count
    ordered = sort xs
    rank percentile = fromMaybe first (listToMaybe (drop index ordered))
      where index = fromInteger ((percentile * toInteger count - 1) `quot` 100)

summarizeRun :: Word64 -> Word64 -> [FrameMeasurement] -> RunSummary
summarizeRun rendering elapsed frames = RunSummary
  { summaryJobs = count
  , summaryMissingRenderReports = missing
  , summaryImagesWritten = written
  , summaryImagesDropped = dropped
  , summaryImagesFailed = failed
  , summaryStartsLate = lateCount startLatenessNSec
  , summarySubmissionsPastNext = lateCount submitPastNextNSec
  , summaryFencesObservedPastNext = lateCount fenceObservedPastNextNSec
  , summaryRenderElapsedNSec = rendering
  , summaryElapsedNSec = elapsed
  , summaryRenderJobsPerSecond = rate rendering
  , summaryJobsPerSecond = rate elapsed
  , summaryDurations = durations
  , summaryPasses = passes
  }
  where
    count = length frames
    missing = length [() | frame <- frames, not (isJust (measuredRender frame))]
    written = length [() | CaptureWritten _ _ <- map measuredCapture frames]
    dropped = length [() | CaptureDropped _ <- map measuredCapture frames]
    failed = length [() | CaptureFailed _ _ <- map measuredCapture frames]
    lateCount field = length [() | frame <- frames, Just n <- [field (measuredTiming frame)], n > 0]
    rate n | n > 0 && count > 0 = Just (fromIntegral count * 1e9 / fromIntegral n)
           | otherwise = Nothing
    durations = [(metric, durationStats (mapMaybe (sampleDuration metric) frames))
                | metric <- [minBound .. maxBound]]
    groups = Map.fromListWith (++)
      [ ((measuredView frame, index, passExtent pass), [passGPUNSec pass >>= finite])
      | frame <- frames, Just report <- [measuredRender frame]
      , (index, pass) <- zip [0 ..] (reportPasses report)
      ]
    passes = [PassSummary view index extent (length samples) (durationStats (catMaybes samples))
             | ((view, index, extent), samples) <- Map.toAscList groups]

sampleDuration :: DurationMetric -> FrameMeasurement -> Maybe Double
sampleDuration metric frame = case metric of
  CpuStartInterval -> ns (cpuStartIntervalNSec timing)
  SubmissionInterval -> ns (submissionIntervalNSec timing)
  FenceObservedInterval -> ns (fenceObservedIntervalNSec timing)
  CpuCall -> ns (difference (cpuStartedAtNSec timing) (cpuReturnedAtNSec timing))
  CpuPrepare -> ns (framePrepareNSec . reportMetrics <$> render)
  CpuFenceWait -> ns (frameFenceWaitNSec . reportMetrics <$> render)
  CpuEncode -> ns (frameEncodeNSec . reportMetrics <$> render)
  CpuSubmit -> ns (frameSubmitNSec . reportMetrics <$> render)
  CpuAcquire -> ns (reportAcquireNSec <$> render)
  CpuPresentCall -> ns (framePresentCallNSec . reportMetrics <$> render)
  CpuReadback -> ns (render >>= reportReadbackNSec)
  LockstepWait -> ns (lockstepReturnedAtNSec timing >>= difference (cpuReturnedAtNSec timing))
  GpuFrame -> render >>= frameGPUNSec . reportMetrics >>= finite
  CpuStartToFenceObserved -> ns (fenceObservedAtNSec timing >>= difference (cpuStartedAtNSec timing))
  SubmitToFenceObserved -> ns (submittedAtNSec timing >>= \t -> fenceObservedAtNSec timing >>= difference t)
  StartLateness -> ns (startLatenessNSec timing)
  SubmitPastNext -> ns (submitPastNextNSec timing)
  FenceObservedPastNext -> ns (fenceObservedPastNextNSec timing)
  PngQueue -> ns (pngQueueNSec <$> png)
  PngEncode -> ns (pngEncodeNSec <$> png)
  PngWrite -> ns (pngWriteNSec <$> png)
  where
    ns = fmap fromIntegral
    timing = measuredTiming frame
    render = measuredRender frame
    png = case measuredCapture frame of
      CaptureWritten _ metrics -> Just metrics
      _ -> Nothing

finite :: Double -> Maybe Double
finite n
  | isNaN n || isInfinite n || n < 0 = Nothing
  | otherwise = Just n

-- | Records are in input order with an initial clock calibration and final
-- summary. Omitted measurements are JSON null. A capture file is relative
-- to the selected output directory, so reports can move with their images.
runRecords :: RunReport -> [Value]
runRecords run = calibration ++ map frameValue (runMeasurements run) ++ [summaryValue run]
  where
    calibration = [Object
      [ ("type", Text "calibration")
      , ("clock", Text "GHC.Clock.getMonotonicTimeNSec")
      , ("originNSec", integer (runOriginNSec run))
      , ("pairedReads", statsValue stats)
      ] | Just stats <- [runClockCalibration run]]

frameValue :: FrameMeasurement -> Value
frameValue frame = Object
  [ ("type", Text "frame")
  , ("frame", integer (measuredFrame frame))
  , ("view", Text (measuredView frame))
  , ("sceneTime", Object [("numerator", Whole (numerator time)), ("denominator", Whole (denominator time))])
  , ("serial", integer (measuredSerial frame))
  , ("timing", Object (hostTiming ++ renderTiming))
  , ("passes", maybe Null (Array . zipWith passValue [0 ..] . reportPasses) render)
  , ("capture", captureValue (measuredCapture frame))
  ]
  where
    time = measuredSceneTime frame
    timing = measuredTiming frame
    render = measuredRender frame
    hostTiming =
      [ ("scheduledAtNSec", optional integer (scheduledAtNSec timing))
      , ("nextScheduledAtNSec", optional integer (nextScheduledAtNSec timing))
      , ("cpuStartedAtNSec", integer (cpuStartedAtNSec timing))
      , ("cpuReturnedAtNSec", integer (cpuReturnedAtNSec timing))
      , ("lockstepReturnedAtNSec", optional integer (lockstepReturnedAtNSec timing))
      , ("submittedAtNSec", optional integer (submittedAtNSec timing))
      , ("fenceObservedAtNSec", optional integer (fenceObservedAtNSec timing))
      ]
    renderTiming =
      [(metricName metric ++ "NSec", optional Number (sampleDuration metric frame))
      | metric <- [CpuStartInterval .. FenceObservedPastNext]]

passValue :: Int -> PassMetrics -> Value
passValue index pass = Object
  [ ("index", integer index)
  , ("extent", extentValue (passExtent pass))
  , ("drawCalls", integer (passDrawCalls pass))
  , ("streams", integer (passStreams pass))
  , ("instances", integer (passInstances pass))
  , ("triangles", integer (passTriangles pass))
  , ("gpuNSec", optional Number (passGPUNSec pass >>= finite))
  ]

captureValue :: CaptureOutcome -> Value
captureValue outcome = Object $ case outcome of
  CaptureDisabled -> status "disabled"
  CaptureDropped file -> status "dropped" ++ filename file ++
    [("reason", Object [("code", Text "capture-slots-full")])]
  CaptureFailed file failure -> status "failed" ++ filename file ++ [("reason", failureValue failure)]
  CaptureWritten file timing -> status "written" ++ filename file ++
    [ ("queueNSec", integer (pngQueueNSec timing))
    , ("encodeNSec", integer (pngEncodeNSec timing))
    , ("writeNSec", integer (pngWriteNSec timing))
    , ("bytes", integer (pngBytes timing))
    ]
  where
    status text = [("status", Text text)]
    filename file = [("file", Text file)]

failureValue :: PngFailure -> Value
failureValue failure = Object $ case failure of
  InvalidPngPixels err -> reason "invalid-pixels" ++ [("detail", Text (show err))]
  PngDestinationExists -> reason "destination-exists"
  PngFileError operation code -> reason "io-error" ++
    [("operation", Text (operationName operation)), ("win32Code", integer code)]
  PngInvalidWriteCount requested actual -> reason "invalid-write-count" ++
    [("requestedBytes", integer requested), ("actualBytes", integer actual)]
  where reason code = [("code", Text code)]

operationName :: PngOperation -> String
operationName OpenTemporary = "open-temporary"
operationName WriteTemporary = "write-temporary"
operationName CloseTemporary = "close-temporary"
operationName PublishPng = "publish-png"

summaryValue :: RunReport -> Value
summaryValue run = Object
  [ ("type", Text "summary")
  , ("mode", Text (modeName (runCapture run)))
  , ("extent", extentValue (runExtent run))
  , ("jobs", integer (summaryJobs summary))
  , ("missingRenderReports", integer (summaryMissingRenderReports summary))
  , ("captureSlots", integer slots)
  , ("imagesWritten", integer (summaryImagesWritten summary))
  , ("imagesDropped", integer (summaryImagesDropped summary))
  , ("imagesFailed", integer (summaryImagesFailed summary))
  , ("startsLate", integer (summaryStartsLate summary))
  , ("submissionsPastNext", integer (summarySubmissionsPastNext summary))
  , ("fencesObservedPastNext", integer (summaryFencesObservedPastNext summary))
  , ("renderElapsedNSec", integer (summaryRenderElapsedNSec summary))
  , ("elapsedNSec", integer (summaryElapsedNSec summary))
  , ("finalizationNSec", integer (summaryElapsedNSec summary - summaryRenderElapsedNSec summary))
  , ("renderJobsPerSecond", optional Number (summaryRenderJobsPerSecond summary))
  , ("jobsPerSecond", optional Number (summaryJobsPerSecond summary))
  , ("displayLatency", Null)
  , ("displayLatencyReason", Text "offscreen")
  , ("durations", Object [(metricName metric, optional statsValue stats) | (metric, stats) <- summaryDurations summary])
  , ("passes", Array (map passSummaryValue (summaryPasses summary)))
  ]
  where
    summary = runSummary run
    slots = case runCapture run of
      Archive _ -> imageSlots
      Realtime _ -> imageSlots
      _ -> 0

passSummaryValue :: PassSummary -> Value
passSummaryValue pass = Object
  [ ("view", Text (summaryPassView pass))
  , ("index", integer (summaryPassIndex pass))
  , ("extent", extentValue (summaryPassExtent pass))
  , ("count", integer (summaryPassCount pass))
  , ("gpu", optional statsValue (summaryPassGpu pass))
  ]

modeName :: Capture -> String
modeName Benchmark = "benchmark"
modeName Lockstep = "lockstep"
modeName (Archive _) = "archive"
modeName (Realtime _) = "realtime"

metricName :: DurationMetric -> String
metricName metric = case show metric of
  start : end -> toLower start : end
  [] -> []

statsValue :: DurationStats -> Value
statsValue stats = Object
  [ ("unit", Text "ns")
  , ("count", integer (durationCount stats))
  , ("mean", Number (durationMeanNSec stats))
  , ("p95", Number (durationP95NSec stats))
  , ("p99", Number (durationP99NSec stats))
  , ("max", Number (durationMaxNSec stats))
  ]

extentValue :: (Int, Int) -> Value
extentValue (width, height) = Array [integer width, integer height]

optional :: (a -> Value) -> Maybe a -> Value
optional = maybe Null

integer :: Integral a => a -> Value
integer = Whole . toInteger
