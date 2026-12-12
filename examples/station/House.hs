-- | The transport strip is painted after the scene. Photographs use the scene
-- before decoration, even when the shutter itself is on screen.
module House (House, withHouse, decorate) where

import Data.ByteString qualified as BS
import Data.Maybe (mapMaybe)
import GameIO.Graphics (Color (..), Frame (..), OverlayBatch (..), Renderer, Vertex (..))
import GameIO.Graphics.Compositor (Picture (..))
import GameIO.Text (decodeFontFace, pixelSize, runAdvance)
import GameIO.Text.Atlas (buildAtlas)
import GameIO.Text.Render (AtlasTexture, atlasTextBatch, withAtlasTexture)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)
import Text.Printf (printf)
import Transport qualified as T

newtype House = House (Maybe AtlasTexture)

withHouse :: Renderer -> (House -> IO a) -> IO a
withHouse renderer use = do
  windows <- maybe "C:/Windows" id <$> lookupEnv "WINDIR"
  file <- tryIOError (BS.readFile (windows </> "Fonts" </> "segoeui.ttf"))
  let atlas = do
        bytes <- right file
        font <- right (decodeFontFace 0 bytes)
        px <- pixelSize 25
        right (buildAtlas 512 font px [' ' .. '~'])
  case atlas of
    Nothing -> use (House Nothing)
    Just loaded -> withAtlasTexture renderer loaded (use . House . Just)
  where
    right = either (const Nothing) Just

data TextAlign = FromLeft | Centred | FromRight

type Point = (Float, Float)

decorate :: House -> (Int,Int) -> T.Transport -> Bool -> Maybe String -> Picture k -> Picture k
decorate house size state sound notice clean@(Picture layers result)
  | opacity <= 0 && notice == Nothing = clean
  | otherwise = Picture layers (append <$> result)
  where
    geometry = T.panel size
    opacity = T.panelOpacity geometry state
    s = T.panelScale geometry
    T.Box l t r b = T.panelBounds geometry
    hot = T.pointer state >>= T.hit geometry
    paint (Color red green blue alpha) = Color red green blue (alpha * opacity)
    ink = paint (Color 0.88 0.90 0.87 0.98)
    faint = paint (Color 0.49 0.62 0.66 0.86)
    accent = paint (Color 0.96 0.70 0.36 1)
    shade = paint (Color 0.016 0.026 0.039 0.94)
    rim = paint (Color 0.45 0.59 0.65 0.32)
    field = paint (Color 0.21 0.31 0.37 0.49)
    lifted = paint (Color 0.33 0.44 0.48 0.63)
    backing =
      rect shade (T.Box l t r b) ++ bar rim (1*s) (l,t) (r,t)
      ++ bar rim (1*s) (l,b) (r,b)
      ++ concatMap control (T.panelControls geometry)
    holder = if opacity > 0 then OverlayBatch Nothing backing : captions else []
    append frame = frame { frameOverlay = frameOverlay frame ++ holder ++ notifications }
    time = T.shotTime (T.shot state)
    phase = fromRational (time / T.loopSeconds)
    silent = T.muted state || T.volume state == 0 || not sound
    paused = T.playback state == T.Paused
    control (label, box@(T.Box x y u v)) = case label of
      T.Timeline ->
        let rail = v - 2*s
            spot = x + phase * (u-x)
            tick a = let at = x + a * (u-x) in bar faint (1*s) (at,rail-2*s) (at,rail+2*s)
        in bar faint (1*s) (x,rail) (u,rail)
          ++ bar accent (2*s) (x,rail) (spot,rail)
          ++ concatMap tick [0.25, 0.50, 0.75, 1]
          ++ diamond accent (spot,rail) (4*s)
      T.Rain -> slider box (T.shotRain (T.shot state)) True
      T.Volume -> slider box (T.volume state) (sound && not silent)
      _ -> let tint = if hot == Just label then lifted else field
               fore = if label == T.PlayPause || hot == Just label then accent else ink
           in rect tint box ++ button fore label ((x+u)/2,(y+v)/2)
    slider (T.Box x _ u v) value enabled =
      let rail = v - 5*s
          mark = x + value * (u-x)
          fore = if enabled then accent else faint
      in bar faint (1*s) (x,rail) (u,rail)
        ++ bar fore (2*s) (x,rail) (mark,rail)
        ++ diamond fore (mark,rail) (3.5*s)
    button tint label (cx,cy) =
      let point a z = (cx+a*s,cy+z*s)
          line a z c d = bar tint (1.45*s) (point a z) (point c d)
          triangle a z c d e f = tri tint (point a z) (point c d) (point e f)
      in case label of
        T.PlayPause | paused -> triangle (-4) (-6) 6 0 (-4) 6
                    | otherwise -> line (-3) (-5) (-3) 5 ++ line 3 (-5) 3 5
        T.StepBack -> triangle 4 (-5) (-3) 0 4 5 ++ line (-5) (-5) (-5) 5
        T.StepForward -> triangle (-4) (-5) 3 0 (-4) 5 ++ line 5 (-5) 5 5
        T.Photograph -> line (-7) (-4) 7 (-4) ++ line 7 (-4) 7 5
          ++ line 7 5 (-7) 5 ++ line (-7) 5 (-7) (-4)
          ++ line (-3) (-6) 2 (-6) ++ diamond tint (point 0 0.5) (2.4*s)
        T.Mute ->
          triangle (-6) (-2) 0 (-6) 0 6 ++ triangle (-6) (-2) 0 6 (-6) 2
          ++ if silent then line 3 (-2) 7 2 ++ line 3 2 7 (-2)
                        else line 3 (-3) 5 0 ++ line 5 0 3 3
        _ -> []
    captions = mapMaybe id
      ([ textBatch house FromLeft ink (l+14*s,t+22*s) (13*s) (printf "%05.2f / 24.00" (min 23.99 (fromRational time) :: Double))
       , textBatch house FromRight faint (r-14*s,t+22*s) (12*s) hint
       ] ++ mapMaybe sliderText (T.panelControls geometry))
    hint = case hot of
      Just T.PlayPause -> if paused then "Play   Space" else "Pause   Space"
      Just T.StepBack -> "Previous frame   Left"
      Just T.StepForward -> "Next frame   Right"
      Just T.Photograph -> "Save photograph   P"
      Just T.Mute | not sound -> "Audio disabled"
                  | silent -> "Enable sound   M"
                  | otherwise -> "Mute   M"
      Just T.Rain -> "Adjust rain   Wheel"
      Just T.Volume -> if sound then "Adjust volume   - / +" else "Audio disabled"
      _ -> "Drag to seek"
    sliderText (label, T.Box x y u _) = case label of
      T.Rain -> Just (readout "Rain" (percentage (T.shotRain (T.shot state))))
      T.Volume -> Just (readout "Volume" (if silent then "Off" else percentage (T.volume state)))
      _ -> Nothing
      where
        readout name value = case
            (textBatch house FromLeft ink (x,y+13*s) (12*s) name,
             textBatch house FromRight faint (u,y+13*s) (12*s) value) of
          (Just (OverlayBatch texture a), Just (OverlayBatch _ z)) -> Just (OverlayBatch texture (a ++ z))
          _ -> Nothing
    percentage :: Float -> String
    percentage fraction = show (round (fraction * 100) :: Int) ++ "%"
    notifications = case notice of
      Nothing -> []
      Just caption ->
        let center = fromIntegral (fst size) / 2
            base = 40*s
            background = rect (Color 0.016 0.026 0.039 0.94)
              (T.Box (center-143*s) (base-22*s) (center+143*s) (base+9*s))
        in case textBatch house Centred (Color 0.96 0.88 0.72 1) (center,base) (14*s) caption of
          Nothing -> []
          Just text -> [OverlayBatch Nothing background, text]

textBatch :: House -> TextAlign -> Color -> Point -> Float -> String -> Maybe OverlayBatch
textBatch (House Nothing) _ _ _ _ _ = Nothing
textBatch (House (Just atlas)) align tint (anchor,baseline) height label = do
  (run,batch) <- at anchor
  let advance = realToFrac (runAdvance run) * height / 25
  case align of
    FromLeft -> pure batch
    Centred -> snd <$> at (anchor-advance/2)
    FromRight -> snd <$> at (anchor-advance)
  where
    at x = either (const Nothing) Just
      (atlasTextBatch atlas (realToFrac x) (realToFrac baseline) (realToFrac height / 25) 0.1 tint label)

rect :: Color -> T.Box -> [Vertex]
rect tint (T.Box l t r b) = quad tint (l,t) (r,t) (r,b) (l,b)

diamond :: Color -> Point -> Float -> [Vertex]
diamond tint (x,y) radius = quad tint (x-radius,y) (x,y-radius) (x+radius,y) (x,y+radius)

bar :: Color -> Float -> Point -> Point -> [Vertex]
bar tint width (x,y) (u,v) = quad tint (x+ox,y+oy) (u+ox,v+oy) (u-ox,v-oy) (x-ox,y-oy)
  where
    dx = u-x
    dy = v-y
    scale = width / (2 * max 0.001 (sqrt (dx*dx+dy*dy)))
    ox = -dy*scale
    oy = dx*scale

quad :: Color -> Point -> Point -> Point -> Point -> [Vertex]
quad tint a b c d = tri tint a b c ++ tri tint a c d

tri :: Color -> Point -> Point -> Point -> [Vertex]
tri tint a b c = map (\(x,y) -> Vertex x y 0 0 0 tint) [a,b,c]
