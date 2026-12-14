module Main (main) where

import Cockpit qualified
import Command
import Control.Concurrent (threadDelay)
import Control.Exception
  ( Exception, SomeAsyncException, SomeException, catch, displayException
  , fromException, throwIO )
import Control.Monad (foldM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Word (Word64)
import Director qualified as D
import Flight
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Graphics qualified as G
import GameIO.Graphics.Compositor qualified as C
import GameIO.Image qualified as Image
import GameIO.Input qualified as I
import GameIO.Platform qualified as P
import GameIO.Platform.Borderless (withBorderlessToggle)
import GameIO.Studio (Value (..), encodeJSON)
import GameIO.Studio qualified as S
import GameIO.Studio.Native qualified as N
import Inspect qualified
import System.Directory (createDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO
  ( Handle, IOMode (..), hGetContents', hIsTerminalDevice, hPutStr, hPutStrLn, hSetEncoding, stderr
  , stdout, utf8, utf8_bom, withFile )
import Tidal qualified
import Tidal.Sound qualified as Sound

data Failure = Arguments Invalid | Editing S.Issue | FileIssue FilePath S.Issue
             | NoFrames | FailedCheck | IncompleteCapture | InvalidPhoto Image.ImageError
  deriving Show

instance Exception Failure

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  runApp `catch` handle
  where
    handle :: SomeException -> IO ()
    handle failure
      | Just async <- fromException failure :: Maybe SomeAsyncException = throwIO async
      | otherwise = do
          hPutStrLn stderr (encodeJSON (diagnostic failure))
          exitFailure

diagnostic :: SomeException -> Value
diagnostic failure = Object
  ([ ("type",Text "error"), ("message",Text (displayException failure))
   , ("help",Text "gameio help") ] ++ details)
  where
    details = case fromException failure of
      Just (Arguments _) -> code "arguments"
      Just (FileIssue path issue) -> ("file",Text path) : editing issue
      Just (Editing issue) -> editing issue
      Just NoFrames -> code "no-frames"
      Just FailedCheck -> code "check-failed"
      Just IncompleteCapture -> code "incomplete-capture"
      Just (InvalidPhoto _) -> code "invalid-photo"
      Nothing -> code "runtime"
    editing (S.AtLine line problem) = ("line",int line) : case problem of
      S.OutsideScope key -> track "outside-scope" key
      S.UnknownTrack key -> track "unknown-track" key
      S.BadValue key raw _ -> ("value",Text raw) : track "bad-value" key
      S.CameraWithTick key -> track "camera-with-tick" key
      S.BadSyntax -> code "syntax"
      S.BadTime _ -> code "time"
      S.BadTick _ -> code "tick"
      S.TooEarly earliest actual -> code "early-tick" ++ [("earliest",int earliest),("actual",int actual)]
      S.TooLate actual -> code "late-tick" ++ [("actual",int actual)]
    editing (S.WrongHeader required) = ("expected",Text required) : code "header"
    editing _ = code "timeline"
    track kind key = ("track",Text key) : code kind
    code kind = [("code",Text kind)]

runApp :: IO ()
runApp = do
  req <- getArgs >>= either (throwIO . Arguments) pure . parse
  desk <- edited D.flightDesk
  case action req of
    Help -> putStr help
    Schema -> putStrLn (encodeJSON (Object
      [ ("type",Text "schema"), ("desk",S.describe desk)
      , ("sampleRate",int Sound.soundRate), ("example", Text D.example)
      , ("commands",Text help) ]))
    verb -> do
      film <- foldM load (S.emptyTake desk) (inputs req)
      case verb of
        Take -> do
          result <- if null (inputs req)
            then edited (S.readTake S.WholeTake D.example film)
            else pure film
          case output req of
            Nothing -> putStr (S.writeTake result)
            Just path -> createDirectory path >> writeFilm path result
        Play -> play req film
        _ -> offline req film
  where
    load film (scope,path) = do
      source <- withFile path ReadMode $ \h -> hSetEncoding h utf8_bom >> hGetContents' h
      either (throwIO . FileIssue path) pure (S.readTake scope source film)

edited :: Either S.Issue a -> IO a
edited = either (throwIO . Editing) pure

int :: Integral a => a -> Value
int = Whole . toInteger

scalar :: Float -> Value
scalar = Number . realToFrac

vec :: G.Vec3 -> Value
vec (G.Vec3 x y z) = Array (map scalar [x,y,z])

origin :: Request -> Rational
origin req = case origins req of
  x:_ -> x
  [] -> 0

quality :: Request -> Tidal.Sampling
quality req = case sampling req of Native -> Tidal.Native; Fine -> Tidal.Fine

session :: Request -> D.Movie -> [Value]
session req film = Object
  [ ("type",Text "session"), ("version",Whole 1), ("command",Text (show (action req)))
  , ("tickHz",Whole tickHz), ("sampleRate",int Sound.soundRate)
  , ("first",Text (S.showSeconds (origin req))), ("fps",int (framesPerSecond req))
  , ("extent",Array [int (fst (size req)),int (snd (size req))])
  , ("sampling",Text (show (sampling req)))
  , ("renderExtent",let (w,h) = Tidal.renderSize (quality req) (size req)
                    in Array [int w,int h])
  , ("views",Array (map (Text . D.lensName) (views req))) ] :
  map cueRecord (S.takeCues film)

cueRecord :: S.Cue -> Value
cueRecord cue = Object
  [ ("type",Text "cue"), ("time",Text (S.showSeconds t))
  , ("track",Text (S.cueTrack cue)), ("value",Text (S.cueValue cue))
  , ("appliedTick",maybe Null int (S.cueTick cue))
  , ("simulationDelayNSec",maybe Null (int . latency) (S.cueTick cue)) ]
  where
    t = S.cueTime cue
    latency n = round ((toInteger n % tickHz - t) * 1000000000) :: Integer

sample :: Int -> D.Frame -> Value
sample index frame = Object
  [ ("type",Text "sample"), ("frame",int index), ("view",Text name)
  , ("time",Text (S.showSeconds t)), ("seconds",Number (fromRational t))
  , ("tick",int (D.before frame)), ("nextTick",int (D.after frame))
  , ("alpha",Number (fromRational (D.alpha frame)))
  , ("soundFrame",int (floor (t * fromIntegral Sound.soundRate) :: Integer))
  , ("position",vec (G.Vec3 (shotX s) (shotY s) (shotZ s)))
  , ("velocity",vec (G.Vec3 (shotVx s) (shotVy s) (shotVz s)))
  , ("bank",scalar (shotBank s)), ("pitch",scalar (shotPitch s)), ("flap",scalar (shotFlap s))
  , ("wingTips",Array [vec left,vec right])
  , ("camera",Object [("lens",Text name), ("yaw",scalar (shotYawTrim s))
                     ,("pitch",scalar (shotPitchTrim s)), ("zoom",scalar (shotZoom s))]) ]
  where
    s = D.shot frame
    name = D.lensName (shotLens s)
    t = D.instant frame
    (left,right) = Tidal.wingTips s

manyViews :: Request -> [D.Frame] -> [(Int,D.Frame)]
manyViews req frames = [(index,f {D.shot = (D.shot f) {shotLens = lens}})
                        | (index,f) <- zip [0..] frames, lens <- requested f]
  where
    requested f = if null (views req) then [shotLens (D.shot f)] else views req

writeFilm :: FilePath -> D.Movie -> IO ()
writeFilm dir film = withFile (dir </> "scene.take") WriteMode $ \h -> do
  hSetEncoding h utf8
  hPutStr h (S.writeTake film)

outDir :: Maybe FilePath -> IO FilePath
outDir specified = do
  now <- getMonotonicTimeNSec
  let path = fromMaybe ("tidal-" ++ show now) specified
  createDirectory path
  pure path

-- The full machine record goes to stdout without a directory. With an
-- output directory stdout is a small receipt, even for a long capture.
records :: Maybe FilePath -> [Value] -> IO ()
records Nothing rows = mapM_ (putStrLn . encodeJSON) rows
records (Just dir) rows = do
  let path = dir </> "report.ndjson"
  withFile path WriteMode $ \h -> hSetEncoding h utf8 >> mapM_ (hPutStrLn h . encodeJSON) rows
  let summary = case reverse rows of
        v:_ -> v
        [] -> Null
  putStrLn (encodeJSON (Object [("type",Text "receipt"), ("report",Text path), ("result",summary)]))

offline :: Request -> D.Movie -> IO ()
offline req film = do
  path <- if elem (action req) [Capture,Inspect,Sound]
    then Just <$> outDir (output req)
    else traverse (outDir . Just) (output req)
  traverse_ (flip writeFilm film) path
  let emit values = records path (session req film ++ values)
  case (action req,path) of
    (Check,_) -> do
      (ok,values) <- check film
      emit values
      unless ok (throwIO FailedCheck)
    (Sound,Just dir) -> sound req dir film >>= emit
    _ -> do
      samples <- edited (D.frames film (schedule req))
      let shots = manyViews req samples
          report = map (uncurry sample) shots
      case (action req,path) of
        (Trace,_) -> emit report
        (Inspect,Just dir) -> case shots of
          [(_,f)] -> Inspect.runInspect (quality req) (size req) (D.shot f) dir
          _ -> throwIO NoFrames
        (Capture,Just dir) -> render req film shots
          (if asynchronous req then N.Realtime dir else N.Archive dir) (emit . (report ++))
        (Bench,_) -> render req film shots
          (if lockstep req then N.Lockstep else N.Benchmark) (emit . (report ++))
        _ -> throwIO NoFrames

sound :: Request -> FilePath -> D.Movie -> IO [Value]
sound req dir film = do
  let durationFrames = round ((origin req + interval req) * fromIntegral Sound.soundRate) - sourceFrame
      stride = Sound.soundRate `div` fromInteger tickHz
      sourceFrame = round (origin req * fromIntegral Sound.soundRate) :: Int
      timeline = [i % tickHz | i <- [0 .. round (duration * fromInteger tickHz)]]
  frames <- edited (D.frames film timeline)
  let table = IntMap.fromDistinctAscList (zip [0..] (map D.shot frames))
      lookupFrame i = IntMap.findWithDefault (shotAt (fromRational duration)) (i `div` stride) table
  Sound.writeSound (dir </> "scene.wav") sourceFrame durationFrames lookupFrame
  pure [Object [("type",Text "sound"), ("file",Text "scene.wav")
               ,("sourceFrame",int sourceFrame)
               ,("frames",int durationFrames), ("sampleRate",int Sound.soundRate)]]

check :: D.Movie -> IO (Bool,[Value])
check film = do
  let replay hz = edited (D.frames film [i % hz | i <- [0 .. 20*hz]])
      every n frames = [f | (i,f) <- zip [0::Int ..] frames, mod i n == 0]
      body = map D.shot
  thirty <- replay 30
  sixty <- replay 60
  full <- replay tickHz
  reopened <- edited (D.flightDesk >>= S.readTake S.WholeTake (S.writeTake film) . S.emptyTake)
  afterSave <- edited (D.frames reopened (map D.instant full))
  let matches = body thirty == body (every 2 sixty) && body sixty == body (every 2 full)
      identical = full == afterSave
      across = filter (\f -> abs (D.instant f - 10) <= 1/120) full
      crossing = case map D.shot across of
        [a,b,c] -> shotZ a > 0 && shotZ b == 0 && shotZ c < 0
          && abs (shotBank a - shotBank c) < 0.3 && abs (shotY a - shotY c) < 0.5
        _ -> False
      good = matches && identical && crossing
  pure (good, map (uncurry sample) (zip [1199..] across) ++
    [Object [("type",Text "check"),("ok",Boolean good)
            ,("sameAt30_60_120",Boolean matches),("sameAfterSave",Boolean identical)
            ,("crossing",Boolean crossing),("ticks",int (length full - 1))]])

render :: Request -> D.Movie -> [(Int,D.Frame)] -> N.Capture -> ([Value] -> IO ()) -> IO ()
render req film shots mode emit = do
  start <- getMonotonicTimeNSec
  (info,run) <- G.withOffscreenRenderer $ \renderer ->
    Tidal.withGallery renderer $ \gallery ->
      C.withCompositor renderer $ \compositor -> do
        loaded <- getMonotonicTimeNSec
        unless (cold req) (rehearse req film gallery compositor)
        ready <- getMonotonicTimeNSec
        let job (i,f) = N.Job i (D.lensName (shotLens (D.shot f))) (D.instant f)
                            (Tidal.pictureWith (quality req) gallery (size req) (D.shot f))
            info = Object
              [ ("type",Text "setup"), ("adapter",Text (G.rendererAdapterName renderer))
              , ("loadNSec",int (loaded-start)), ("rehearsalNSec",int (ready-loaded))
              , ("cold",Boolean (cold req)), ("display",Null) ]
        result <- N.runFrames renderer compositor (size req) mode (map job shots)
        pure (info,result)
  emit (info : N.runRecords run)
  let summary = N.runSummary run
  when (N.summaryImagesFailed summary /= 0 || N.summaryMissingRenderReports summary /= 0)
    (throwIO IncompleteCapture)

rehearse :: Request -> D.Movie -> Tidal.Gallery -> C.Compositor -> IO ()
rehearse req film gallery compositor = do
  frames <- edited (D.frames film [0,5,10,15])
  forM_ frames $ \frame -> C.rehearse compositor (size req)
    (Tidal.pictureWith (quality req) gallery (size req) (D.shot frame))

play :: Request -> D.Movie -> IO ()
play req film = do
  console <- hIsTerminalDevice stderr
  let progress message = when console (hPutStrLn stderr message)
  progress "\n  TIDAL GLASS    /    Haskell Game IO\n"
  unless (mute req) $ progress "  Synthesizing Soundings..."
  folder <- traverse (outDir . Just) (output req)
  let (w,h) = size req
      title = "Tidal Glass    |    WASD fly    Drag orbit    Wheel zoom    Right-drag seek    "
           ++ "Space pause    Tab lens    P save    F11 full screen    Pad: left stick fly, LB/RB lens, A pause"
      withAudio action' = if mute req then action' (const (pure ())) else Sound.withSound action'
  withAudio $ \publish -> withLog folder $ \logger ->
    P.withDeferredWindow (P.WindowConfig title w h) $ \window ->
      withBorderlessToggle window $ \toggle ->
        G.withRenderer window $ \renderer ->
          Tidal.withGallery renderer $ \gallery ->
            C.withCompositor renderer $ \compositor -> do
              P.setWindowMinimumSize window 480 270
              progress "  Rehearsing the crossing..."
              rehearse req film gallery compositor
              void (G.drainReports renderer)
              progress "  WASD fly    Drag orbit    Space pause    P photo    Esc close"
              progress "  Pad: Left stick / D-pad fly    LB/RB lens    A/Menu pause    X photo    Y replay"
              P.showWindow window
              P.setGamepadInput window True
              do
                now <- getMonotonicTimeNSec
                editor <- edited (D.begin film (origin req) now)
                let flush = case logger of
                      Nothing -> pure ()
                      Just hLog -> G.drainReports renderer >>= mapM_ (logRow hLog . completion)
                    exit final = do
                      publish Nothing
                      G.waitRenderer renderer
                      flush
                      forM_ folder $ \dir -> do
                        writeFilm dir (D.movie final)
                        records (Just dir) (session req (D.movie final) ++ [sample 0 (D.currentFrame final)])
                    loop frameIndex previous = do
                      batch <- P.pollWindowEventsObserved window
                      stamp <- getMonotonicTimeNSec
                      canvas <- P.windowFramebufferSize window
                      (next,effects) <- edited (D.operate canvas stamp (map I.replayWindowEvent batch) previous)
                      if elem D.Quit effects
                        then exit next
                        else do
                          when (elem D.Fullscreen effects) toggle
                          captured <- P.windowPointerCaptured window
                          when (captured /= D.dragging next) (P.setPointerCapture window (D.dragging next))
                          actual@(width,height) <- P.windowFramebufferSize window
                          if width <= 0 || height <= 0
                            then publish Nothing >> threadDelay 20000
                            else do
                              let current = D.currentFrame next
                                  clean = Tidal.pictureWith (quality req) gallery actual (D.shot current)
                                  shown = Cockpit.overlay actual next clean
                              publish $ if D.paused next then Nothing else
                                Just (fromRational (D.speed next),D.shot current)
                              status <- C.present compositor actual shown
                              forM_ logger $ \file -> do
                                finished <- getMonotonicTimeNSec
                                serial <- G.rendererLastSubmission renderer
                                logRow file (live frameIndex stamp finished serial status batch next)
                                flush
                              when (elem D.Save effects)
                                (saveStill folder compositor actual clean next)
                              when (status /= G.FramePresented || D.paused next) (threadDelay 8000)
                          loop (frameIndex+1) next
                loop 0 editor

saveStill :: Maybe FilePath -> C.Compositor -> (Int,Int) -> C.Picture Tidal.Pass -> D.Editor -> IO ()
saveStill parent compositor size' clean editor = do
  now <- getMonotonicTimeNSec
  let path = fromMaybe "." parent </> ("tidal-" ++ show now)
  createDirectory path
  pixels <- C.photograph compositor size' clean
  image <- either (throwIO . InvalidPhoto) pure
    (Image.rgbaImage (G.pixelWidth pixels) (G.pixelHeight pixels) (G.pixelRGBA8 pixels))
  BS.writeFile (path </> "still.png") (Image.encodePng image)
  writeFilm path (D.movie editor)
  records (Just path) [sample 0 (D.currentFrame editor)]

withLog :: Maybe FilePath -> (Maybe Handle -> IO a) -> IO a
withLog Nothing use = use Nothing
withLog (Just dir) use = withFile (dir </> "live.ndjson") WriteMode $ \h -> do
  hSetEncoding h utf8
  use (Just h)

logRow :: Handle -> Value -> IO ()
logRow h = hPutStrLn h . encodeJSON

-- Record event times and sequence numbers only. A native event may contain
-- typed text or composition data. Only approved game controls enter the take.
live :: Int -> Word64 -> Word64 -> Word64 -> G.FrameStatus -> [I.ObservedWindowEvent] -> D.Editor -> Value
live index stamp finished serial status batch editor = Object
  [ ("type",Text "present"), ("frame",int index), ("clockNSec",int stamp)
  , ("returnedNSec",int finished), ("displayedNSec",Null)
  , ("serial",if status == G.FramePresented then int serial else Null)
  , ("status",Text (show status)), ("sample",sample index (D.currentFrame editor))
  , ("edits",Array [Object [("sequence",int seqNo),("cue",cueRecord entry)]
                  | (seqNo,entry) <- D.accepted editor])
  , ("events",Array (map arrival batch)) ]
  where
    arrival event = Object
      [ ("sequence", int (I.windowEventSequence (I.observedWindowEvent event)))
      , ("queueEstimateNSec",maybe Null int (I.observedQueueTiming event >>= I.queueEstimatedNSec))
      , ("receiptNSec",int (I.windowEventTimeNSec (I.observedWindowEvent event)))
      , ("occurrenceNSec",int (I.windowEventTimeNSec (I.replayWindowEvent event))) ]

completion :: G.FrameReport -> Value
completion report = Object
  [ ("type",Text "completion"), ("serial",int (G.frameSubmissionIndex metrics))
  , ("submittedNSec",int (G.reportSubmittedAtNSec report))
  , ("observedNSec",int (G.reportCompletedAtNSec report))
  , ("gpuNSec",maybe Null Number (G.frameGPUNSec metrics))
  , ("presentCallNSec",int (G.framePresentCallNSec metrics)) ]
  where metrics = G.reportMetrics report
