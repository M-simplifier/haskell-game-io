module Main (main) where

import Command qualified as CLI
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ratio ((%))
import Data.Word (Word32, Word64)
import Director qualified as D
import Flight
import GameIO.Input qualified as Input
import GameIO.Replay qualified as R
import GameIO.Studio qualified as S

ensure :: String -> Bool -> IO ()
ensure name passed = unless passed (fail name)

ok :: Show e => Either e a -> IO a
ok = either (fail . show) pure

main :: IO ()
main = do
  independentGame
  replay
  nativeGestures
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
      key :: Word32 -> Bool -> Input.WindowEvent
      key code down = Input.WindowKeyChanged (Input.KeyMessage code 0 False down False)
      operate editor now batch = ok (D.operate size (now * ms)
        [Input.TimedWindowEvent (t*ms) i event | (i,(t,event)) <- zip [0..] batch] editor)
      ms = 1000000 :: Word64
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

commands :: IO ()
commands = do
  capture <- ok (CLI.parse (words "capture --at 0 --frames 480 --fps 24 --views chase,reverse --size 960x540"))
  ensure "exact capture schedule" (CLI.schedule capture == [i%24 | i <- [0..479]])
  ensure "two views" (CLI.views capture == [Chase,Reverse])
  forM_ ["capture --at 20 --frames 2","trace --fps 0","capture --views chase,chase",
         "bench --size 0x10","trace --at 1,0","inspect --views chase,reverse","sound --at 21",
         "play --out a --out b","capture --input --views chase","bench --async","check --mute"] $ \cmd ->
    ensure ("invalid: " ++ cmd) (isLeft (CLI.parse (words cmd)))
