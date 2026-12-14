module Main (main) where

import Command qualified as CLI
import Control.Monad (foldM, forM_, unless)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ratio ((%))
import Data.Word (Word32, Word64)
import Director qualified as D
import Flight
import GameIO.Input qualified as Input
import GameIO.Replay qualified as R
import GameIO.Studio qualified as S
import Text.Read (readMaybe)

ensure :: String -> Bool -> IO ()
ensure name passed = unless passed (fail name)

ok :: Show e => Either e a -> IO a
ok = either (fail . show) pure

main :: IO ()
main = do
  independentGame
  replay
  nativeGestures
  gamepadFlight
  gamepadLoop
  continuousSteering
  gamepadTransport
  commands
  putStrLn "Studio laws passed"

-- A second game knows nothing about flying. A camera operator cannot change
-- the ledger, even by adding a later line to an otherwise valid take.
independentGame :: IO ()
independentGame = do
  rate <- ok (R.mkTickRate 10)
  let goal = S.Input "score" (S.Range "points" 0 8) round :: S.Track Int Float
      lens = S.Camera "crop" (S.Range "ratio" 0 1) S.Linear const
      step _ points total = total + sum points
      title = "gameio-take 1 score 10\n"
  desk <- ok (S.desk "score" rate 1 [goal,lens])
  ensure "duplicate controls" (isLeft (S.desk "score" rate 1 [goal,goal]))
  let take0 = S.emptyTake desk
  take1 <- ok (S.readTake S.InputOnly (title ++ "0 score 4 2\n0.2 score 3\n") take0)
  take2 <- ok (S.readTake S.CameraOnly (title ++ "0 crop 0\n1 crop 1\n") take1)
  ensure "only the camera changed" (S.takeTape take2 == S.takeTape take1)
  ensure "time interpolation" (S.direct take2 (3/8) 0 == Right 0.375)
  ensure "restricted desk" (isLeft (S.readTake S.CameraOnly (title ++ "0 crop 1\n0 score 7") take2))
  ensure "narrow grant" (isLeft (S.readTake (S.Only ("score" :| [])) (title ++ "0 crop 0") take2))
  ensure "bad grant" (isLeft (S.insertCues (S.Only ("wrong" :| [])) [] take2))
  ensure "bad take" (isLeft (S.readTake S.WholeTake ("gameio-take 1 other 10\n") take2))
  forM_ ["0 score NaN","0.2 score 8 1","1 crop 2","0 crop 0 1","1/0 crop 1","1.1 crop 1",
         "0 crop 1e99999999","0 crop 1e9","0 score 3 12","0 crop 1\n0.2 wrong 2"] $ \row ->
    ensure ("invalid: " ++ row) (isLeft (S.readTake S.WholeTake (title ++ row) take2))
  forM_ ["0 crop 1 # cut", "1/4 crop 0", "0.25 score 1"] $ \row -> do
    cut <- ok (S.readTake S.WholeTake (title ++ row) take2)
    readBack <- ok (S.readTake S.WholeTake (S.writeTake cut) take0)
    ensure "canonical take round trip" (S.writeTake cut == S.writeTake readBack)
  score <- ok (S.samples step 0 take2 [0,1/10,3/20,1/5,1])
  ensure "late input kept its real tick" (map R.afterState score == [0,0,7,7,7])
  ensure "before vs after" (map R.beforeState score == [0,0,0,7,7])
  ensure "no clock reversal" (isLeft (S.samples step 0 take2 [1,0]))
  ensure "bound direct" (isLeft (S.direct take2 2 0))
  ensure "exact time" (all (\t -> S.parseSeconds (S.showSeconds t) == Just t)
    [0,1/3,0.01,1/1000000000,1199/120])
  ensure "machine output" (S.encodeJSON (S.Array [S.Text "\"\n\\",S.Number (0/0)])
                           == "[\"\\\"\\u000a\\\\\",null]")

replay :: IO ()
replay = do
  desk <- ok D.flightDesk
  let base = S.emptyTake desk
  flight <- ok (S.readTake S.WholeTake D.example base)
  let loop fps film = ok (D.frames film [n % fps | n <- [0..20*fps]])
      every n xs = [x | (i,x) <- zip [0::Int ..] xs, mod i n == 0]
  reference <- loop 120 base
  full <- loop 120 flight
  ensure "steering changes the route" (map (shotX . D.shot) full /= map (shotX . D.shot) reference)
  forM_ [30,60,120] $ \fps -> do
    run <- loop fps flight
    ensure ("same poses at " ++ show fps) (run == every (fromInteger (div 120 fps)) full)
  cuts <- ok (D.frames base [0,5,10,13,20])
  ensure "route knots"
    (map (\f -> let s = D.shot f in (shotX s,shotY s,shotZ s)) cuts ==
       [(-14,2,120),(5,-5,60),(0,0,0),(6,2,-36),(-6,5,-120)])
  let camera = "gameio-take 1 tidal-glass 120\n10 lens side\n9 zoom 1\n11 zoom 2"
  film <- ok (S.readTake S.CameraOnly camera base)
  shots <- ok (D.frames film [1199/120,10,1201/120])
  ensure "lens switch preserves trajectory"
    (map (shotLens . D.shot) shots == [Chase,Side,Side]
     && map (shotX . D.shot) shots == map (shotX . D.shot) (take 3 (drop 1199 reference)))
  ensure "focus" (any ((==1.5) . shotZoom . D.shot) shots)

nativeGestures :: IO ()
nativeGestures = do
  desk <- ok D.flightDesk
  start <- ok (D.begin (S.emptyTake desk) 0 0)
  let size = (1280,720)
  (fly,_) <- operate start 500 [(0,Input.WindowFocusChanged True),(50,key 0x44 True)]
  ensure "bank early" (shotX (D.shot (D.currentFrame fly)) > shotX (shotAt 0.5))
  (between,_) <- operate fly 501 []
  (late,_) <- operate between 505 [(499,key 0x44 False)]
  ensure "late input kept outside the previous bracket"
    (case D.accepted late of
       [(0,cue)] -> S.cueTick cue == Just 62
       _ -> False)
  prior <- ok (D.frames (D.movie late) [501/1000])
  ensure "late input never rewrites the visible pose" (prior == [D.currentFrame between])
  (still,_) <- operate fly 1000 [(600,key 0x44 False),(750,key 0x20 True),(760,key 0x20 False)]
  ensure "pause inside one batch" (D.paused still && D.playhead still == 3/4)
  (orbit,effects) <- operate still 1600
    [(1100,Input.WindowPointerButton Input.PointerLeft True 170 150)
    ,(1200,Input.WindowPointerMoved 200 180),(1300,Input.WindowPointerButton Input.PointerLeft False 200 180)
    ,(1350,Input.WindowPointerWheel 0 120 0 0),(1400,key 0x33 True),(1450,key 0x50 True)]
  let stillShot = D.shot (D.currentFrame orbit)
  ensure "inspect without advancing" (D.playhead orbit == 3/4 && effects == [D.Save]
    && shotLens stillShot == Reverse && shotYawTrim stillShot > 0 && shotZoom stillShot > 1)
  saved <- ok (S.readTake S.WholeTake (S.writeTake (D.movie orbit)) (S.emptyTake desk))
  fromDisk <- ok (D.frames saved [0.5,0.75])
  ensure "earlier pose unaffected by a later drag" (fromDisk == map D.currentFrame [fly,orbit])
  (scrub,_) <- operate orbit 1800 [(1700,Input.WindowPointerButton Input.PointerRight True 640 100)]
  ensure "middle of rail" (D.playhead scrub == 10 && D.dragging scrub)
  (rest,_) <- operate scrub 2000 [(1900,Input.WindowFocusChanged False)]
  ensure "focus loss releases the pointer" (not (D.dragging rest) && D.paused rest)
  forM_ (D.controls size) $ \(button,x,y) ->
    ensure "clickable control" (D.buttonAt size (round x,round y) == Just button)

key :: Word32 -> Bool -> Input.WindowEvent
key code down = Input.WindowKeyChanged (Input.KeyMessage code 0 False down False)

operate :: D.Editor -> Word64 -> [(Word64, Input.WindowEvent)] -> IO (D.Editor, [D.Effect])
operate editor now batch = ok (D.operate (1280,720) (now * ms)
  [Input.TimedWindowEvent (t*ms) i event | (i,(t,event)) <- zip [0..] batch] editor)
  where ms = 1000000

gamepadFlight :: IO ()
gamepadFlight = do
  desk <- ok D.flightDesk
  let base = S.emptyTake desk
      primary = Input.WindowGamepad Input.Pad2
      secondary = Input.WindowGamepad Input.Pad3
      stick = Input.padSample [] (19000,16000) (0,0) 0 0
      diagonal = Input.padSample [Input.PadRight,Input.PadDown] (-20000,20000) (0,0) 0 0
      center = Just Input.neutralSample
      edits editor = [(S.cueTrack cue,value) | (_,cue) <- D.accepted editor,
                      Just value <- [readMaybe (S.cueValue cue) :: Maybe Float]]
  start <- ok (D.begin base 0 0)
  (armed,blocked) <- operate start 40
    [(0,Input.WindowFocusChanged True)
    ,(10,primary (Just (Input.padSample [Input.PadA,Input.PadRB,Input.PadX] (20000,0) (0,0) 0 0)))
    ,(20,primary center)]
  ensure "held controls on connection are inert"
    (null (D.accepted armed) && null blocked && not (D.paused armed))
  (sameTick,_) <- operate armed 200 [(50,primary (Just stick)),(50,primary (Just diagonal)),(50,primary center)]
  unedited <- ok (D.frames base [1/5])
  ensure "same-tick edits keep host order and the final neutral value"
    (map fst (D.accepted sameTick) == [0,0,1,1,2,2] && unedited == [D.currentFrame sameTick])
  (fly,_) <- operate armed 300 [(50,primary (Just stick))]
  ensure "analog steering keeps intermediate values on both axes"
    (case edits fly of
       [("rudder",x),("lift",y)] -> x > y && x < 1 && y > 0
       _ -> False)
  let flown = D.shot (D.currentFrame fly)
      unpiloted = shotAt (realToFrac (D.playhead fly))
  ensure "analog steering moves the glider" (shotX flown > shotX unpiloted && shotY flown > shotY unpiloted)
  (late,_) <- operate fly 305 [(280,primary center)]
  let earlier = D.playhead fly
  prior <- ok (D.frames (D.movie late) [earlier])
  ensure "late stick release preserves the previous visible pose"
    (edits late == [("rudder",0),("lift",0)] && prior == [D.currentFrame fly])
  (both,_) <- operate fly 320 [(302,secondary center),(309,secondary (Just diagonal))]
  ensure "lower-numbered active pad keeps both axes" (null (D.accepted both))
  (keyboard,_) <- operate both 350 [(330,key 0x41 True)]
  ensure "keyboard takes only its held axis" (edits keyboard == [("rudder",-1)])
  (fallback,_) <- operate keyboard 400 [(380,primary Nothing)]
  ensure "disconnect keeps the keyboard and gives the other pad the free axis"
    (edits fallback == [("lift",-1)])
  (free,_) <- operate fallback 430 [(420,key 0x41 False)]
  ensure "releasing keyboard restores the other pad's D-pad over its stick"
    (edits free == [("rudder",1)])
  (unplugged,_) <- operate free 460 [(440,secondary Nothing)]
  ensure "disconnect clears both axes" (edits unplugged == [("rudder",0),("lift",0)])
  (blurred,_) <- operate fallback 460 [(450,Input.WindowFocusChanged False)]
  ensure "focus loss clears both input sources and pauses"
    (edits blurred == [("rudder",0),("lift",0)] && D.paused blurred)
  (returned,_) <- operate blurred 500 [(470,Input.WindowFocusChanged True),(480,secondary (Just diagonal))]
  ensure "refocus requires neutral before steering again" (null (D.accepted returned) && not (D.paused returned))
  (rearmed,_) <- operate returned 520 [(505,secondary center),(510,secondary (Just diagonal))]
  ensure "neutral rearms steering" (edits rearmed == [("rudder",1),("lift",-1)])
  let written = S.writeTake (D.movie rearmed)
  saved <- ok (S.readTake S.WholeTake written base)
  ensure "analog input round-trips as conventional takes" (S.writeTake saved == written)
  fromDisk <- ok (D.frames saved (map D.playhead [fly,both,keyboard,blurred,returned,rearmed]))
  ensure "recording follows the displayed flight"
    (fromDisk == map D.currentFrame [fly,both,keyboard,blurred,returned,rearmed])

gamepadLoop :: IO ()
gamepadLoop = do
  desk <- ok D.flightDesk
  let base = S.emptyTake desk
      pad = Input.WindowGamepad Input.Pad1 . Just
      stick = Input.padSample [] (24000,0) (0,0) 0 0
      center = pad Input.neutralSample
  start <- ok (D.begin base (199/10) 0)
  (flying,_) <- operate start 75 [(0,Input.WindowFocusChanged True),(1,center),(20,pad stick)]
  (looped,_) <- operate flying 150 []
  neutralFrame <- ok (D.frames base [1/20])
  ensure "a held stick continues through the loop even with no new samples"
    (D.playhead looped == 1/20 && neutralFrame /= [D.currentFrame looped]
     && null (D.accepted looped)
     && any (\cue -> S.cueTime cue == 0 && S.cueTick cue == Just 1) (S.takeCues (D.movie looped)))
  (released,_) <- operate looped 260 [(160,center)]
  ensure "release after the cut records neutral in the new pass"
    (case D.accepted released of
       [(0,cue)] -> S.cueTrack cue == "rudder" && S.cueValue cue == "0" && S.cueTime cue == 3/50
       _ -> False)
  (nextLoop,_) <- operate released 20350 []
  let written = S.writeTake (D.movie released)
  saved <- ok (S.readTake S.WholeTake written base)
  fromDisk <- ok (D.frames saved (map D.playhead [looped,released,nextLoop]))
  ensure "an untouched loop replays the saved steering without creating a new live edit"
    (null (D.accepted nextLoop) && S.writeTake (D.movie nextLoop) == written
     && fromDisk == map D.currentFrame [looped,released,nextLoop])

-- Insert controls on either side of a fractional playhead. Compare every
-- frame against a full import followed by one uninterrupted replay.
continuousSteering :: IO ()
continuousSteering = do
  desk <- ok D.flightDesk
  let base = S.emptyTake desk
      sample = Input.WindowGamepad Input.Pad1 . Just
      change (previous,frames) t = do
        let axis k = fromIntegral (9000 + (t*k) `mod` 23000)
            pad = Input.padSample [] (axis 193,axis 311) (0,0) 0 0
        (next,_) <- operate previous t [(t,sample pad)]
        pure (next,D.currentFrame next:frames)
  first <- ok (D.begin base 0 0)
  (ready,_) <- operate first 0 [(0,Input.WindowFocusChanged True),(0,sample Input.neutralSample)]
  (edited,seen) <- foldM change (ready,[]) [4,8..4000]
  film <- ok (S.readTake S.WholeTake (S.writeTake (D.movie edited)) base)
  let displayed = reverse seen
  restored <- ok (D.frames film (map D.instant displayed))
  ensure "continuous steering matches the serialized take at all 1000 frames"
    (length (S.takeCues film) == 2000 && displayed == restored)

gamepadTransport :: IO ()
gamepadTransport = do
  desk <- ok D.flightDesk
  start <- ok (D.begin (S.emptyTake desk) 0 0)
  let sample buttons = Input.WindowGamepad Input.Pad1
        (Just (Input.padSample buttons (0,0) (0,0) 0 0))
      lens = shotLens . D.shot . D.currentFrame
  (paused,_) <- operate start 300
    [(0,Input.WindowFocusChanged True),(10,sample []),(100,sample [Input.PadLB])
    ,(250,sample [Input.PadLB,Input.PadA,Input.PadStart])]
  ensure "previous lens wraps once, and either pause button toggles only once"
    (D.playhead paused == 1/4 && D.paused paused && lens paused == Follow)
  (photo,effects) <- operate paused 500
    [(320,sample [Input.PadX,Input.PadRB]),(400,sample [Input.PadX])]
  ensure "photo and lens changes work while paused"
    (effects == [D.Save] && D.paused photo && lens photo == Chase)
  (running,_) <- operate photo 600 [(520,sample [Input.PadStart])]
  ensure "menu resumes at its event time" (D.playhead running == 33/100 && not (D.paused running))
  (replayed,_) <- operate running 800 [(700,sample [Input.PadY])]
  ensure "replay returns to the beginning" (D.playhead replayed == 1/10 && lens replayed == Follow)

commands :: IO ()
commands = do
  capture <- ok (CLI.parse (words "capture --at 0 --frames 480 --fps 24 --views chase,reverse --size 960x540"))
  ensure "exact capture schedule" (CLI.schedule capture == [i%24 | i <- [0..479]])
  ensure "two views" (CLI.views capture == [Chase,Reverse])
  forM_ ["capture --at 20 --frames 2","trace --fps 0","capture --views chase,chase",
         "bench --size 0x10","trace --at 1,0","inspect --views chase,reverse","sound --at 21",
         "play --out a --out b","capture --input --views chase","bench --async","check --mute"] $ \cmd ->
    ensure ("invalid: " ++ cmd) (isLeft (CLI.parse (words cmd)))
