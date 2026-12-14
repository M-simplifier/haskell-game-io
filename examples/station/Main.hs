module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception
  ( SomeAsyncException, SomeException, bracket, catch, displayException
  , fromException, throwIO, try )
import Control.Monad (foldM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.Maybe (isJust)
import Data.Ratio ((%))
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Data.Word (Word32, Word64)
import Foreign.C.String (CWString, withCWString)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Audio qualified as Audio
import GameIO.Audio.Score (StereoSample (..), renderStereo, writeWave)
import GameIO.Graphics qualified as G
import GameIO.Graphics.Compositor qualified as C
import GameIO.Image qualified as Image
import GameIO.Input qualified as Pad
import GameIO.Platform qualified as W
import GameIO.Platform.Borderless (withBorderlessToggle)
import GameIO.Platform.Icon (withWindowIcon)
import GameIO.Studio (Value (..), encodeJSON)
import GameIO.Studio.Native qualified as Studio
import House qualified
import Nocturne qualified
import Platform qualified
import StationCLI
import System.Directory
  ( createDirectory, createDirectoryIfMissing, doesFileExist, doesPathExist, getHomeDirectory
  , removeFile )
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
  ( IOMode (WriteMode), hClose, hPutStrLn, hSetEncoding, openBinaryTempFile
  , stderr, stdout, utf8, withFile )
import System.IO.Error (tryIOError)
import Transport qualified as T

main :: IO ()
main = do
  forM_ [stdout,stderr] $ \handle -> void (tryIOError (hSetEncoding handle utf8))
  parsed <- parse <$> getArgs
  let visible = case parsed of
        Right (Play options) -> not (playHidden options)
        _ -> False
  either (throwIO . userError) dispatch parsed `catch` failed visible
  where
    failed :: Bool -> SomeException -> IO ()
    failed visible problem
      | Just async <- fromException problem :: Maybe SomeAsyncException = throwIO async
      | otherwise = do
          warn (displayException problem)
          when visible $
            withCWString (displayException problem) $ \message ->
              withCWString "Last Platform" $ \title ->
                void (messageBox nullPtr message title 0x10)
          exitFailure

foreign import ccall safe "MessageBoxW"
  messageBox :: Ptr () -> CWString -> CWString -> Word32 -> IO Int32

dispatch :: Command -> IO ()
dispatch command = case command of
  Help -> void (tryIOError (putStr help))
  Play options -> play options
  Still scene path -> do
    withNewFile path $ \temporary ->
      withScene $ \_ gallery compositor ->
        saveImage compositor (sceneSize scene) (picture gallery (sceneSize scene) (firstShot scene)) temporary
    receipt [("type", Text "still"), ("file", Text path)]
  Capture scene schedule dir -> do
    createDirectory dir
    record scene schedule (Studio.Archive dir) (Just (dir </> "report.ndjson"))
  Sound start seconds path -> do
    let first = T.scorePosition Nocturne.sampleRate start
        count = round (seconds * fromIntegral Nocturne.sampleRate)
    withNewFile path $ \temporary -> do
      sample <- checkedScore
      writeWave temporary Nocturne.sampleRate count $ \i ->
        sample ((first + i) `mod` Nocturne.scoreFrames)
    receipt [("type", Text "sound"), ("file", Text path), ("frames", int count)
            ,("sampleRate", int Nocturne.sampleRate)]
  Bench scene schedule lockstep output -> record scene schedule
    (if lockstep then Studio.Lockstep else Studio.Benchmark) output
  Check output -> check output

firstShot :: Scene -> T.Shot
firstShot scene = T.Shot (T.wrapTime (sceneOrigin scene)) (sceneParallax scene) (sceneRain scene)

picture :: Platform.Platform -> (Int,Int) -> T.Shot -> C.Picture Platform.Pass
picture gallery size' sample = Platform.picture gallery size'
  (T.sceneSeconds (T.shotTime sample)) (T.shotParallax sample) (T.shotRain sample)

withScene :: (G.Renderer -> Platform.Platform -> C.Compositor -> IO a) -> IO a
withScene use =
  G.withOffscreenRenderer $ \renderer ->
    Platform.withPlatform renderer $ \gallery ->
      C.withCompositor renderer (use renderer gallery)

record :: Scene -> Schedule -> Studio.Capture -> Maybe FilePath -> IO ()
record scene schedule mode output = do
  traverse_ vacant output
  start <- getMonotonicTimeNSec
  (setup, report) <- withScene $ \renderer gallery compositor -> do
    loaded <- getMonotonicTimeNSec
    let size' = sceneSize scene
        first = firstShot scene
        at instant = picture gallery size' first { T.shotTime = instant }
        job index instant = Studio.Job index "platform" instant (at instant)
    C.rehearse compositor size' (at (sceneOrigin scene))
    void (G.drainReports renderer)
    ready <- getMonotonicTimeNSec
    result <- Studio.runFrames renderer compositor size' mode $
      zipWith job [0 ..] (frameTimes (sceneOrigin scene) schedule)
    let setup = Object
          [ ("type", Text "setup")
          , ("adapter", Text (G.rendererAdapterName renderer))
          , ("extent", Array [int (fst size'), int (snd size')])
          , ("origin", Number (fromRational (sceneOrigin scene)))
          , ("loopSeconds", Number (fromRational T.loopSeconds))
          , ("seconds", Number (fromRational (duration schedule)))
          , ("fps", int (frameRate schedule))
          , ("rain", Number (realToFrac (sceneRain scene)))
          , ("parallax", Number (realToFrac (sceneParallax scene)))
          , ("loadNSec", int (loaded - start))
          , ("warmupNSec", int (ready - loaded))
          ]
    pure (setup, result)
  emit output (setup : Studio.runRecords report)
  let summary = Studio.runSummary report
  unless (Studio.summaryMissingRenderReports summary == 0
      && Studio.summaryImagesFailed summary == 0
      && Studio.summaryImagesDropped summary == 0)
    (throwIO (userError "Capture or measurements are incomplete. See the run report."))

saveImage :: (Ord key, Show key) => C.Compositor -> (Int,Int) -> C.Picture key -> FilePath -> IO ()
saveImage compositor extent scene path = do
  pixels <- C.photograph compositor extent scene
  image <- either (throwIO . userError . show) pure
    (Image.rgbaImage (G.pixelWidth pixels) (G.pixelHeight pixels) (G.pixelRGBA8 pixels))
  BS.writeFile path (Image.encodePng image)

vacant :: FilePath -> IO ()
vacant path = do
  exists <- doesPathExist path
  when exists (throwIO (userError ("Output already exists: " ++ path)))

withNewFile :: FilePath -> (FilePath -> IO a) -> IO a
withNewFile path build = do
  vacant path
  bracket (openBinaryTempFile (takeDirectory path) (takeFileName path ++ ".part")) clean $
    \(temporary, handle) -> do
      hClose handle
      result <- build temporary
      Studio.publishNewFile temporary path
      pure result
  where
    clean (temporary, handle) = do
      void (tryIOError (hClose handle))
      void (tryIOError (removeFile temporary))

int :: Integral a => a -> Value
int = Whole . toInteger

emit :: Maybe FilePath -> [Value] -> IO ()
emit Nothing values = mapM_ (void . tryIOError . hPutStrLn stdout . encodeJSON) values
emit (Just path) values = do
  withNewFile path $ \temporary -> withFile temporary WriteMode $ \handle -> do
    hSetEncoding handle utf8
    mapM_ (hPutStrLn handle . encodeJSON) values
  receipt [("type", Text "report"), ("file", Text path)]

receipt :: [(String, Value)] -> IO ()
receipt fields = emit Nothing [Object fields]

warn :: String -> IO ()
warn = void . tryIOError . hPutStrLn stderr . ("Last Platform: " ++)

checkedScore :: IO (Int -> StereoSample)
checkedScore = do
  unless (Nocturne.sampleRate > 0
    && fromIntegral Nocturne.scoreFrames == T.loopSeconds * fromIntegral Nocturne.sampleRate)
    (throwIO (userError "The score must contain one complete 24-second loop."))
  Nocturne.scoreAt

withSound :: Bool -> (Maybe (Audio.Audio, Audio.Voice) -> IO a) -> IO a
withSound silent use
  | silent = use Nothing
  | otherwise = do
      sample <- checkedScore
      pcm <- renderStereo Nocturne.sampleRate Nocturne.scoreFrames sample
      endpoint <- try (Audio.openAudio Audio.defaultAudioConfig)
      case endpoint of
        Left (failure :: Audio.AudioError) -> warn (displayException failure) >> use Nothing
        Right audio -> bracket (pure audio) Audio.closeAudio $ \owned -> do
          options <- either throwIO pure (Audio.voiceOptions Audio.Loop 0 0)
          started <- try $ do
            voice <- Audio.playSound owned pcm options
            Audio.pauseVoice voice
            pure (owned, voice)
          case started of
            Left (failure :: Audio.AudioError) -> warn (displayException failure) >> use Nothing
            Right source -> use (Just source)

-- Keep endpoint recovery on its own clock. A paused film can still lose
-- its device. An unrecoverable error should only retire the soundtrack.
data Playback = Playback !Audio.Audio !Audio.Voice !Word64 !VoiceState

-- Read the cumulative counters once, after the last frame. A missing
-- endpoint and an endpoint with zero late packets are different results.
endpointReport :: Audio.Audio -> IO Value
endpointReport audio = do
  format <- Audio.readAudioFormat audio
  stats <- Audio.readAudioStats audio
  pure $ Object
    [ ("sampleRate", int (Audio.audioSampleRate format))
    , ("devicePeriodNs", int (Audio.audioDevicePeriodNs format))
    , ("bufferFrames", int (Audio.audioDeviceBufferFrames format))
    , ("packets", int (Audio.submittedPackets stats))
    , ("frames", int (Audio.submittedFrames stats))
    , ("emptyQueue", int (Audio.emptyDeviceQueueEvents stats))
    , ("pastPadding", int (Audio.exceededPaddingDeadline stats))
    , ("pastPeriod", int (Audio.exceededDevicePeriod stats))
    , ("maxServiceNs", int (Audio.maximumServiceNs stats))
    , ("maxWakeGapNs", int (Audio.maximumWakeGapNs stats))
    , ("restarts", int (Audio.deviceRestarts stats))
    ]

advanceAudio :: Word64 -> Bool -> T.Transport -> Playback -> IO Playback
advanceAudio now visible transport (Playback audio voice checked state) = do
  nextCheck <- if T.elapsedSeconds checked now < 1
    then pure checked
    else do
      status <- Audio.audioStatus <$> Audio.readAudioStats audio
      case status of
        Audio.AudioRunning -> pure ()
        Audio.AudioRecovering _ -> Audio.requestAudioDeviceRefresh audio
        Audio.AudioFailed failure -> throwIO failure
        Audio.AudioClosed -> throwIO Audio.AudioNotRunning
      pure now
  Playback audio voice nextCheck <$> updateVoice voice now visible transport state

-- The wall clock owns the scene. The loop runs continuously in the mixer
-- while playing, including across t=24. Deliberate seeks and device drift
-- reset the source cursor, then restore gain gradually.
data VoiceState = VoiceState !Bool !Int !Float !Word64 !Word64

updateVoice :: Audio.Voice -> Word64 -> Bool -> T.Transport -> VoiceState -> IO VoiceState
updateVoice voice now visible transport (VoiceState running revision previousGain lastUpdate lastProbe) = do
  settled <- if active && running && T.elapsedSeconds lastProbe now >= 1
    then do
      snapshot <- Audio.readVoice voice
      let distance = abs (Audio.voiceSourceFrame snapshot - cursor) `mod` Nocturne.scoreFrames
      pure (min distance (Nocturne.scoreFrames-distance) < rate `div` 8, now)
    else pure (True, lastProbe)
  let (inSync, probed) = settled
      restart = active && (not running || revision /= T.seekRevision transport || not inSync)
      startingGain = if restart then 0 else previousGain
      step = min 1 (fromRational (T.elapsedSeconds lastUpdate now) / 0.07)
      goal = if T.muted transport then 0 else T.volume transport
      nextGain = let blended = startingGain + step * (goal - startingGain)
                 in if abs (goal-blended) < 0.003 then goal else blended
  when (running && (not active || restart)) $ do
    Audio.setVoiceGain voice 0
    Audio.pauseVoice voice
  when restart $ do
    Audio.seekVoice voice cursor
    Audio.resumeVoice voice
  when (active && not restart && nextGain /= previousGain) $
    Audio.setVoiceGain voice nextGain
  pure (VoiceState active (T.seekRevision transport)
    (if active && not restart then nextGain else 0) now (if restart then now else probed))
  where
    active = visible && T.playback transport == T.Playing
    rate = Nocturne.sampleRate
    cursor = T.scorePosition rate (T.shotTime (T.shot transport))

play :: PlayOptions -> IO ()
play settings = do
  traverse_ vacant (playReport settings)
  let scene = playScene settings
      (width,height) = sceneSize scene
      title = "Last Platform  |  Space pause   P photo   H controls   F11 full screen"
  home <- takeDirectory <$> getExecutablePath
  let icon = home </> "station.ico"
  installed <- doesFileExist icon
  W.withDeferredWindow (W.WindowConfig title width height) $ \window ->
    (if installed then withWindowIcon window icon else id) $
    withBorderlessToggle window $ \fullscreen ->
      G.withRenderer window $ \renderer ->
        Platform.withPlatform renderer $ \gallery ->
          C.withCompositor renderer $ \compositor ->
            House.withHouse renderer $ \house -> do
              W.setWindowMinimumSize window 472 270
              extent <- W.windowFramebufferSize window
              C.rehearse compositor extent (picture gallery extent (firstShot scene))
              void (G.drainReports renderer)
              withSound (playSilent settings) $ \source -> do
                unless (playHidden settings) $ do
                  W.showWindow window
                  W.setGamepadInput window True
                start <- getMonotonicTimeNSec
                let first = T.begin start (sceneOrigin scene) (sceneParallax scene)
                      (sceneRain scene) (playVolume settings) (playSilent settings)
                    mixer = fmap (\(a,v) -> Playback a v start (VoiceState False 0 0 start start)) source
                    unavailable = not (isJust source || playSilent settings)
                    banner = if unavailable then Just ("No audio device", start) else Nothing
                    finish frames state now audioOn = do
                      G.waitRenderer renderer
                      forM_ (playReport settings) $ \path -> do
                        counters <- maybe (pure Null) (endpointReport . fst) source
                        emit (Just path)
                          [Object [("type", Text "preview"), ("frames", int frames)
                            , ("start", Number (fromRational (sceneOrigin scene)))
                            , ("time", Number (fromRational (T.shotTime (T.shot state))))
                            , ("hidden", Boolean (playHidden settings)), ("audio", Boolean audioOn)
                            , ("endpoint", counters)
                            , ("elapsed", Number (fromRational (T.elapsedSeconds start now)))]]
                    loop !frames state sound notice = do
                      events <- map W.replayWindowEvent <$> W.pollWindowEventsObserved window
                      now <- getMonotonicTimeNSec
                      canvas <- W.windowFramebufferSize window
                      let (next, effects, grabbed) = T.operate canvas now events state
                          expired = maybe False (<= T.elapsedSeconds start now) (playDuration settings)
                          currentNotice = notice >>= \(caption, at) ->
                            if T.elapsedSeconds at now < 2.8 then Just (caption, at) else Nothing
                      reported <- foldM (act fullscreen window compositor gallery) currentNotice effects
                      if T.Quit `elem` effects || expired
                        then finish frames next now (isJust sound)
                        else do
                          captured <- W.windowPointerCaptured window
                          when (captured /= grabbed) (W.setPointerCapture window grabbed)
                          actual@(w,h) <- W.windowFramebufferSize window
                          let visible = w > 0 && h > 0
                          result <- try (traverse (advanceAudio now visible next) sound)
                          (playing, caption) <- case result of
                            Left (failure :: Audio.AudioError) -> do
                              warn (displayException failure)
                              pure (Nothing, Just ("Audio disconnected", now))
                            Right updated -> pure (updated, reported)
                          if visible
                            then do
                              let clean = picture gallery actual (T.shot next)
                                  shown = House.decorate house actual next (isJust playing) (fst <$> caption) clean
                              status <- C.present compositor actual shown
                              void (G.drainReports renderer)
                              when (status /= G.FramePresented || T.playback next == T.Paused) (threadDelay 8000)
                              loop (if status == G.FramePresented then frames+1 else frames) next playing caption
                            else threadDelay 20000 >> loop frames next playing caption
                loop (0 :: Int) first mixer banner
  where
    act fullscreen window compositor gallery previous action = case action of
      T.Quit -> pure previous
      T.Fullscreen -> fullscreen >> pure previous
      T.SavePhoto sample -> do
        actual@(w,h) <- W.windowFramebufferSize window
        if w <= 0 || h <= 0
          then pure previous
          else do
            found <- tryIOError (savePhoto (playPhotos settings) compositor gallery actual sample)
            message <- case found of
              Left failure -> warn (displayException failure) >> pure "Could not save photograph"
              Right path -> receipt [("type", Text "photo"), ("file", Text path)] >>
                pure (case playPhotos settings of
                  Nothing -> "Saved to Pictures / Last Platform"
                  Just _ -> "Photograph saved")
            timestamp <- getMonotonicTimeNSec
            pure (Just (message,timestamp))

savePhoto :: Maybe FilePath -> C.Compositor -> Platform.Platform -> (Int,Int) -> T.Shot -> IO FilePath
savePhoto given compositor gallery extent scene = do
  folder <- maybe ((</> "Pictures" </> "Last Platform") <$> getHomeDirectory) pure given
  createDirectoryIfMissing True folder
  stamp <- formatTime defaultTimeLocale "%Y%m%d-%H%M%S" <$> getCurrentTime
  serial <- getMonotonicTimeNSec
  let path = folder </> ("Last Platform-" ++ stamp ++ "-" ++ show serial ++ ".png")
  withNewFile path (saveImage compositor extent (picture gallery extent scene))
  pure path

check :: Maybe FilePath -> IO ()
check output = do
  traverse_ vacant output
  sample <- checkedScore
  let sampleOK i = case sample i of
        StereoSample l r -> all (\v -> not (isNaN v || isInfinite v) && abs v <= 1) [l,r]
      checks = transportChecks ++ gamepadChecks ++ [("finiteStereo", all sampleOK [0 .. Nocturne.scoreFrames-1])]
      result = and (map snd checks)
  emit output [Object [("type", Text "check"), ("ok", Boolean result)
                      ,("checks", Object [(name,Boolean passed) | (name,passed) <- checks])]]
  unless result (throwIO (userError "Transport or score check failed."))

transportChecks :: [(String,Bool)]
transportChecks =
  [ ("wrap", map T.wrapTime [-1,0,24,49] == [23,0,0,1])
  , ("autoplay", T.shotTime (T.shot looped) == 3%4 && T.playback looped == T.Playing)
  , ("frameSequence", map T.wrapTime (frameTimes (47%2) (Schedule 1 2)) == [47%2,0]
                      && length (frameTimes 0 (Schedule 24 30)) == 720)
  , ("oneFrame", T.playback stepped == T.Paused && T.shotTime (T.shot stepped) == 46%60)
  , ("photoUsesItsInputTime", photographed == [T.SavePhoto (T.shot stepped)]
                              && T.shotTime (T.shot reset) == 0)
  , ("dragAndRelease", scrubbing && not released && T.playback dragged == T.Paused
                       && T.shotTime (T.shot dragged) == 1439%60)
  , ("soundClock", T.scorePosition 48000 (24+1%60) == 800 && T.scorePosition 48000 (47%2) == 1128000)
  , ("bounds", (-1) <= T.shotParallax (T.shot moved) && T.shotParallax (T.shot moved) < 0
                 && T.shotRain (T.shot moved) == 0)
  , ("silentPreview", case parse ["play", "--hidden", "--seconds", "0.5"] of
        Right (Play options) -> playHidden options && playSilent options
        _ -> False)
  ]
  where
    extent = (800,450)
    second = 1000000000
    fresh = T.begin 0 (95%4) 0 1 0.48 False
    (looped,_,_) = T.operate extent second [] fresh
    timed = W.TimedWindowEvent second 0
    key k = timed (W.WindowKeyChanged (W.KeyMessage k 0 False True False))
    (stepped,_,_) = T.operate extent second [key 39] looped
    (reset,photographed,_) = T.operate extent second [key 80,key 36] stepped
    middle = case lookup T.Timeline (T.panelControls (T.panel extent)) of
      Just (T.Box l t r b) -> (round ((l+r)/2), round ((t+b)/2))
      Nothing -> (0,0)
    button down x y = timed (W.WindowPointerButton W.PointerLeft down x y)
    (scrubbed,_,scrubbing) = T.operate extent second [uncurry (button True) middle] reset
    (dragged,_,released) = T.operate extent second [button False 999 0] scrubbed
    (moved,_,_) = T.operate extent (second*2)
      [timed (W.WindowPointerMoved 0 0), timed (W.WindowPointerWheel 0 (-1200) 0 0)] looped

gamepadChecks :: [(String,Bool)]
gamepadChecks =
  [ ("padRequiresNeutral", T.playback unarmed == T.Playing && T.playback paused == T.Paused)
  , ("padFrameAndSecondSeek", T.shotTime (T.shot stepped) == 1426%60
                            && T.shotTime (T.shot jumped) == 46%60
                            && T.seekRevision jumped == 2 && T.playback jumped == T.Paused
                            && T.shotTime (T.shot back) == 95%4)
  , ("padPhotoAtInputTime", photos == [T.SavePhoto (T.Shot 0 0 0.5)]
                          && T.shotTime (T.shot photoEnd) == 3%4)
  , ("padNudgesThenHolds", T.shotTime (T.shot held) == 95%4
                          && T.shotParallax (T.shot held) > 0.20
                          && T.shotRain (T.shot held) < 0.40
                          && T.shot held == T.shot stopped
                          && abs (T.shotParallax (T.shot centered)) < 0.001)
  , ("padBounds", T.shotParallax (T.shot limits) == 1 && T.shotRain (T.shot limits) == 0
                 && T.shotParallax (T.shot reversed) == -1 && T.shotRain (T.shot reversed) == 1)
  , ("padFocusLoss", T.shot unfocused == T.shot stopped
                     && T.shot stillUnarmed == T.shot unfocused && T.playback stillUnarmed == T.Paused
                     && T.playback resumed == T.Playing)
  , ("padDisconnect", T.shot disconnected == T.shot stopped && T.playback disconnected == T.Paused
                      && T.playback handedOff == T.Playing)
  ]
  where
    fresh = T.begin 0 (95%4) 0 0.5 0.48 False
    run = T.operate (800,450)
    oneSecond = 1000000000
    quarter = oneSecond `div` 4
    focus at focused = W.TimedWindowEvent at 0 (W.WindowFocusChanged focused)
    sample at slot = W.TimedWindowEvent at 0 . Pad.WindowGamepad slot
    first at = sample at Pad.Pad1 . Just
    buttons pressed = Pad.padSample pressed (0,0) (0,0) 0 0
    steer = Pad.padSample [] (32767,0) (0,0) 255 0
    a = buttons [Pad.PadA]
    neutral = Pad.neutralSample
    (unarmed,_,_) = run 0 [focus 0 True, first 0 a] fresh
    (paused,_,_) = run 0 [first 0 neutral, first 0 a, first 0 a] unarmed
    (stepped,_,_) = run 0 [first 0 (buttons [Pad.PadA, Pad.PadRight])] paused
    (jumped,_,_) = run 0 [first 0 (buttons [Pad.PadRB])] stepped
    (back,_,_) = run 0 [first 0 (buttons [Pad.PadLB]), first 0 (buttons [Pad.PadLeft])] jumped
    (photoEnd,photos,_) = run oneSecond [first 0 neutral, first quarter (buttons [Pad.PadX])] unarmed

    otherNeutral = sample 0 Pad.Pad2 (Just neutral)
    (steering,_,_) = run 0 [otherNeutral, first 0 steer] paused
    (held,_,_) = run quarter [] steering
    (stopped,_,_) = run oneSecond [first quarter neutral] steering
    (centered,_,_) = run (2*oneSecond) [first oneSecond (buttons [Pad.PadY])] stopped
    (limits,_,_) = run (2*oneSecond) [] steering
    (reversed,_,_) = run (4*oneSecond)
      [first (2*oneSecond) (Pad.padSample [] (-32768,0) (0,0) 0 255)] limits

    (unfocused,_,_) = run oneSecond [focus quarter False, first quarter neutral, first quarter a] steering
    (stillUnarmed,_,_) = run oneSecond [focus oneSecond True, first oneSecond a] unfocused
    (resumed,_,_) = run oneSecond [first oneSecond neutral, first oneSecond a] stillUnarmed
    (disconnected,_,_) = run oneSecond
      [sample quarter Pad.Pad2 (Just a), sample quarter Pad.Pad1 Nothing] steering
    (handedOff,_,_) = run oneSecond
      [sample oneSecond Pad.Pad2 (Just neutral), sample oneSecond Pad.Pad2 (Just a)] disconnected
