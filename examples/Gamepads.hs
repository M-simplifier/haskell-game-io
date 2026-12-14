-- | A live view of the same samples and neutral gate used by the films.
-- The diagnostic print is synthetic and never reads a controller.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import GameIO.Graphics
import GameIO.Image (encodePng, rgbaImage)
import GameIO.Input
import GameIO.Platform qualified as W
import GameIO.Text (decodeFontFace, pixelSize, runAdvance)
import GameIO.Text.Atlas (buildAtlas)
import GameIO.Text.Render (AtlasTexture, atlasTextBatch, withAtlasTexture)
import System.Directory (doesPathExist)
import System.Environment (getArgs, lookupEnv)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)
import Text.Printf (printf)

data Panel = Panel !InputState !(Map.Map PadSlot PadSample) deriving Eq

empty :: Panel
empty = Panel initialInput Map.empty

observe :: Panel -> [TimedWindowEvent] -> Panel
observe (Panel controls raw) events =
  Panel (fst (reduceInput controls events)) (List.foldl' track raw events)
  where
    track pads event = case windowEvent event of
      WindowFocusChanged False -> Map.empty
      WindowGamepad slot sample -> maybe (Map.delete slot) (Map.insert slot) sample pads
      _ -> pads

main :: IO ()
main = getArgs >>= \args -> case args of
  [] -> W.withDeferredWindow (W.WindowConfig "Gamepads   /   Haskell Game IO" 1120 624) $ \window ->
    withRenderer window $ \r -> withLabels r $ \labels -> do
      W.setGamepadInput window True
      W.showWindow window
      let loop previous panel = do
            events <- W.pollWindowEventsStamped window
            size@(w,h) <- W.windowFramebufferSize window
            let next = observe panel events
            unless (any (closed . windowEvent) events) $
              if w <= 0 || h <= 0 then threadDelay 25000 >> loop Nothing next
              else if previous == Just (size,next) then threadDelay 8000 >> loop previous next
              else do
                result <- renderFrame r (screen labels size next)
                if result == FramePresented then loop (Just (size,next)) next
                  else threadDelay 16000 >> loop Nothing next
      loop Nothing empty
  ["--check"] -> verify Nothing
  ["--demo",path] -> do
    exists <- doesPathExist path
    when exists (fail "Choose a new filename for the demo print.")
    verify (Just path)
  _ -> fail "Usage: gamepads [--check | --demo FILE.png]"
  where
    closed CloseRequested = True
    closed (WindowKeyChanged k) = keyDown k && keyVirtual k == 27
    closed _ = False

withLabels :: Renderer -> (AtlasTexture -> IO a) -> IO a
withLabels renderer run = do
  root <- fromMaybe "C:/Windows" <$> lookupEnv "WINDIR"
  let tryFonts [] = fail "Install Consolas or Segoe UI for the gamepad monitor."
      tryFonts (name:names) = do
        file <- tryIOError (BS.readFile (root </> "Fonts" </> name))
        let load = do
              bytes <- either (const Nothing) Just file
              face <- either (const Nothing) Just (decodeFontFace 0 bytes)
              size <- pixelSize 32
              either (const Nothing) Just (buildAtlas 1024 face size [' '..'~'])
        maybe (tryFonts names) (\atlas -> withAtlasTexture renderer atlas run) load
  tryFonts ["consola.ttf","segoeui.ttf"]

type Point = (Float,Float)
type Shape = [(Color, Point)]
type Label = (Float, Float, Float, Color, String)

paper, muted, base, line, accent, alert :: Color
paper = Color 0.94 0.95 0.91 1
muted = Color 0.59 0.67 0.73 1
base = Color 0.043 0.081 0.124 1
line = Color 0.17 0.24 0.31 1
accent = Color 0.29 0.91 0.78 1
alert = Color 1 0.66 0.29 1

rect :: Color -> Float -> Float -> Float -> Float -> Shape
rect c x y w h = map (c,) [(x,y),(x+w,y),(x+w,y+h),(x,y),(x+w,y+h),(x,y+h)]

dot :: Color -> Point -> Float -> Shape
dot c centre@(x,y) radius =
  let p i = let t = i*pi/16 in (x+radius*cos t,y+radius*sin t)
  in map (c,) (concat [[centre,p i,p (i+1)] | i <- [0..31]])

screen :: AtlasTexture -> (Int,Int) -> Panel -> Frame
screen font (w,h) (Panel input readings) =
  Frame base [] (OverlayBatch Nothing (map project ink) : captions)
  where
    scale = min (fromIntegral w / 1120) (fromIntegral h / 624)
    ox = (fromIntegral w - 1120 * scale)/2
    oy = (fromIntegral h - 624 * scale)/2
    project (c,(x,y)) = Vertex (ox+x*scale) (oy+y*scale) 0 0 0 c
    label (x,y,size,c,str) = do
      (run,batch) <- either (const Nothing) Just $
        atlasTextBatch font (realToFrac (ox + scale*x)) (realToFrac (oy + scale*y))
          (realToFrac (scale*size/32)) 0 c str
      let shift (Vertex a b z u v tint) =
            Vertex (a-realToFrac (runAdvance run)*size*scale/64) b z u v tint
          shift other = other
      case batch of
        OverlayBatch texture vertices -> Just (texture,map shift vertices)
        _ -> Nothing
    captions = case mapMaybe label labels of
      [] -> []
      runs@((texture,_):_) -> [OverlayBatch texture (concatMap snd runs)]
    rows = [padRow (fromEnum slot+1) (gamepad input slot) (Map.lookup slot readings)
           | slot <- [Pad1 .. Pad4]]
    ink = rect accent 38 32 5 28 ++ rect line 38 111 1044 1
      ++ concatMap fst rows ++ rect line 38 551 1044 1
    labels =
      ([(146,57,32,paper,"GAMEPADS"),(934,51,16,accent,"HASKELL GAME IO   /   XINPUT")
       ,(106,98,14,muted,"SLOT  /  STATE"),(242,98,14,muted,"LEFT"),(341,98,14,muted,"RIGHT")
       ,(480,98,14,muted,"TRIGGERS"),(660,98,14,muted,"D-PAD"),(752,98,14,muted,"STICK")
       ,(824,98,14,muted,"BUMPER"),(907,98,14,muted,"FACE")
       ,(1015,98,14,muted,"MENU")
       ,(247,588,16,muted,"White ring = raw    Solid = in game")
       ,(731,588,16,alert,if hasFocus input then "Release all controls to arm a waiting pad"
                             else "Focus this window to sample the pads")
       ,(1033,588,16,paper,"Esc  Exit")] ++ concatMap snd rows)

padRow :: Int -> PadState -> Maybe PadSample -> (Shape,[Label])
padRow n state raw = (shapes,labels)
  where
    y = 57 + 110 * fromIntegral n
    ready = padReady state
    live = padConnected state
    tint | ready = accent | live = alert | otherwise = muted
    status | ready = "READY" | live = "RELEASE" | otherwise = "OFFLINE"
    sample = fromMaybe neutralSample raw
    shapes = rect line 38 (y+54) 1044 1 ++ dot tint (49,y) 4 ++
      if not live then concat [rect line x y 30 2 | x <- [227,326,465,665,838,1000]]
      else stick 242 (sampleLeftStick sample) (leftStick state)
        ++ stick 341 (sampleRightStick sample) (rightStick state)
        ++ trigger 447 (y-19) (sampleLeftTrigger sample) (leftTrigger state)
        ++ trigger 447 (y+11) (sampleRightTrigger sample) (rightTrigger state)
        ++ concat [button x (y+dy) b | (x,dy,b,_) <- keys]
    labels = [(80,y+7,23,paper,printf "%02d" n),(143,y+5,15,tint,status)] ++
      if not live then [] else
        [(419,y-8,15,paper,"LT"),(419,y+22,15,paper,"RT")
        ,(565,y-8,15,tint,show (sampleLeftTrigger sample))
        ,(565,y+22,15,tint,show (sampleRightTrigger sample))]
        ++ [(x,y+dy+5,15,if down b then base else paper,str) | (x,dy,b,str) <- keys]
    keys = [(x,dy,b,str)
           | (x,(top,bottom)) <- zip [639,681,752,824,886,928]
              [((PadUp,"U"),(PadDown,"D")),((PadLeft,"L"),(PadRight,"R"))
              ,((PadLS,"LS"),(PadRS,"RS")),((PadLB,"LB"),(PadRB,"RB"))
              ,((PadY,"Y"),(PadX,"X")),((PadB,"B"),(PadA,"A"))]
           , (dy,(b,str)) <- [(-18,top),(18,bottom)]]
           ++ [(1015,-18,PadStart,"START"),(1015,18,PadBack,"BACK")]
    down = flip Set.member (sampleButtons sample)
    button x v b =
      let half = if b == PadStart || b == PadBack then 37 else 17
      in rect (if down b then tint else line) (x-half) (v-14) (2*half) 28
    trigger x v value amount = rect line x v 92 8 ++ rect accent x v (92*amount) 8
      ++ rect paper (x+92*fromIntegral value/255-1) (v-2) 2 12
    stick x (a,b) (u,v) =
      let centre = (x,y)
          rawX = fromIntegral a / 32767
          rawY = fromIntegral b / 32767
          k = 33 / max 1 (sqrt (rawX*rawX+rawY*rawY))
          point = (x+k*rawX,y-k*rawY)
      in dot line centre 34 ++ dot base centre 32
        ++ rect line (x-32) y 64 1 ++ rect line x (y-32) 1 64
        ++ dot paper point 9 ++ dot base point 7
        ++ dot tint (x+33*u,y-33*v) 5

verify :: Maybe FilePath -> IO ()
verify output = withOffscreenRenderer $ \r -> withLabels r $ \font ->
  bracket (createRenderTarget r RGBA8 1120 624) (destroyRenderTarget r) $ \target -> do
    let pressed = padSample [PadA,PadLB,PadUp] (20800,16200) (-15400,0) 53 213
        sample slot = WindowGamepad slot . Just
        feed panel = observe panel . zipWith (\i e -> TimedWindowEvent i i e) [0..]
        example = feed empty [WindowFocusChanged True, sample Pad1 neutralSample
          ,sample Pad1 pressed, sample Pad2 (padSample [PadY] (0,0) (0,0) 0 55)
          ,sample Pad3 neutralSample]
        printPanel panel = pixelRGBA8 <$> renderOffscreenReadback r
          [RenderPass target (screen font (1120,624) panel)] target
        rgb x y = BS.take 3 . BS.drop (4*(1120*y+x))
    image <- printPanel example
    reset <- printPanel (feed example [WindowFocusChanged False, WindowFocusChanged True])
    blank <- printPanel (feed empty [WindowFocusChanged True])
    unless (blank == reset && rgb 49 167 image /= rgb 49 277 image
          && rgb 49 387 image == rgb 49 167 image && rgb 49 497 image == rgb 49 497 blank
          && rgb 917 185 image /= rgb 917 405 image) (fail "Gamepad monitor readback")
    case output of
      Nothing -> pure ()
      Just path -> either (fail . show) (BS.writeFile path . encodePng) (rgbaImage 1120 624 image)
    putStrLn "Gamepad monitor passed with synthetic input."
