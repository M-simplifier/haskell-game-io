-- | Drive the editor through its own reducer and render the same layers as
-- the visible player. No desktop input, foreground window or sound device.
module Main (main) where

import Cockpit qualified
import Control.Concurrent (threadDelay)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.Word (Word32)
import Director qualified as D
import Flight
import GameIO.Graphics qualified as G
import GameIO.Graphics.Compositor qualified as C
import GameIO.Image qualified as Image
import GameIO.Input qualified as I
import GameIO.Platform qualified as P
import GameIO.Studio qualified as S
import System.Directory (createDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>))
import Tidal qualified

ok :: Show e => Either e a -> IO a
ok = either (fail . show) pure

main :: IO ()
main = do
  path <- getArgs >>= \args -> case args of
    [dir] -> pure dir
    _ -> fail "usage: studio-native NEW_DIRECTORY"
  createDirectory path
  desk <- ok D.flightDesk
  editor <- ok (D.begin (S.emptyTake desk) 3 0)
  P.withWindowVisibility False (P.WindowConfig "Game IO | Transport check" 1280 720) $ \window ->
    G.withRenderer window $ \renderer ->
      Tidal.withGallery renderer $ \gallery ->
        C.withCompositor renderer $ \compositor -> do
          size <- P.windowFramebufferSize window
          let render = Tidal.picture gallery size
          C.rehearse compositor size (render (shotAt 5))
          void (G.drainReports renderer)
          end <- foldM (draw window size render compositor path) editor [0..240]
          G.waitRenderer renderer
          reports <- G.drainReports renderer
          unless (length reports == 241) (fail "expected one submission per presented frame")
          let script = S.writeTake (D.movie end)
          writeFile (path </> "scene.take") script
          saved <- ok (S.readTake S.WholeTake script (S.emptyTake desk))
          rebuilt <- ok (D.frames saved [D.playhead end])
          unless (rebuilt == [D.currentFrame end]) (fail "native take could not be reproduced")
          putStrLn (G.rendererAdapterName renderer ++ " | " ++ show size ++
            " | 241 hidden presentations, " ++ show (length stills) ++ " swapchain images, take replay passed")

draw :: P.Window -> (Int,Int) -> (Shot -> C.Picture Tidal.Pass) -> C.Compositor
     -> FilePath -> D.Editor -> Int -> IO D.Editor
draw window size render compositor path previous index = do
  void (P.pollWindowEvents window)
  let stamp = fromIntegral index * 1000000000 `div` 60
      events = [I.TimedWindowEvent stamp (fromIntegral (index*10) + i) event
               | (i,event) <- zip [0..] (input size index)]
  (editor,effects) <- ok (D.operate size stamp events previous)
  let frame = D.currentFrame editor
      shot = D.shot frame
      scene = Cockpit.overlay size editor (render shot)
      output = lookup index stills
      submit = case output of
        Nothing -> do
          status <- C.present compositor size scene
          pure (status,Nothing)
        Just _ -> C.presentReadback compositor size scene
      await n = do
        (status,pixels) <- submit
        case status of
          G.FramePresented -> pure pixels
          G.FrameDeferred | n > (0::Int) -> threadDelay 1000 >> await (n-1)
          _ -> fail ("presentation failed: " ++ show status)
      check condition = unless condition (fail ("unexpected editor at " ++ show index ++ ": " ++ show frame))
  case index of
    45 -> check (shotX shot > shotX (shotAt (shotSeconds shot)) + 2 && shotY shot > -2)
    110 -> check (D.paused editor && D.playhead editor == 4.5 && shotYawTrim shot > 0)
    130 -> check (elem D.Save effects && shotLens shot == Side && shotZoom shot > 1)
    145 -> check (D.dragging editor && D.playhead editor == 10)
    150 -> check (D.playhead editor == 1201/120)
    167 -> check (D.speed editor == 0.25)
    239 -> check (D.playhead editor > 11 && not (D.paused editor))
    _ -> pure ()
  pixels <- await 500
  forM_ output $ \file -> case pixels of
    Nothing -> fail "missing swapchain capture"
    Just (G.FramePixels w h rgba) -> do
      when ((w,h) /= size) (fail "capture extent changed")
      decoded <- ok (Image.rgbaImage w h rgba)
      let bytes = Image.encodePng decoded
      BS.writeFile (path </> file ++ ".png") bytes
      verified <- BS.readFile (path </> file ++ ".png") >>= ok . Image.decodeImage
      unless (Image.imageRGBA verified == rgba) (fail "PNG readback differs from swapchain")
      putStrLn (file ++ " " ++ S.showSeconds (D.playhead editor) ++ " " ++ D.lensName (shotLens shot))
  pure editor

stills :: [(Int,String)]
stills =
  [ (0,"opening"), (45,"bank"), (90,"freeze"), (110,"drag"), (130,"side")
  , (145,"scrub"), (150,"tick"), (167,"slow"), (239,"resume") ]

input :: (Int,Int) -> Int -> [I.WindowEvent]
input (width,height) index = case index of
  0 -> [I.WindowFocusChanged True]
  20 -> [down 0x44, down 0x57]
  48 -> [up 0x44]
  80 -> [up 0x57]
  90 -> tap 0x20
  99 -> [I.WindowPointerButton I.PointerLeft True 120 200]
  n | n >= 100 && n <= 109 -> [I.WindowPointerMoved (120+(n-99)*8) (200-(n-99)*3)]
  119 -> [I.WindowPointerButton I.PointerLeft False 200 170]
  120 -> [I.WindowPointerWheel 0 120 200 170]
  124 -> tap 0x34
  130 -> tap 0x50
  138 -> tap 0x30
  141 -> [scrub True]
  146 -> [scrub False]
  150 -> tap 0xbe
  155 -> down 0x10 : tap 0x20
  172 -> [up 0x10]
  180 -> [down 0x25]
  201 -> [up 0x25]
  _ -> []
  where
    scrub pressed = I.WindowPointerButton I.PointerRight pressed (div width 2) (div height 2)
    key :: Word32 -> Bool -> I.WindowEvent
    key code pressed = I.WindowKeyChanged (I.KeyMessage code 0 False pressed False)
    down k = key k True
    up k = key k False
    tap k = [down k, up k]
