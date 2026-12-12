-- | The editor can disappear entirely. The saved image is always taken
-- before this final overlay. Hit areas and drawing share a layout.
module Cockpit (overlay) where

import Director qualified as D
import Data.Set qualified as Set
import Flight (Lens (..), Shot (..), duration)
import GameIO.Graphics (Color (..), Frame (..), OverlayBatch (..), Vertex (..))
import GameIO.Graphics.Compositor (Picture (..))
import GameIO.Studio qualified as S

type Point = (Float,Float)
type Ink = [Vertex]

overlay :: (Int,Int) -> D.Editor -> Picture k -> Picture k
overlay size editor scene@(Picture layers output)
  | D.opacity editor <= 0 = scene
  | otherwise = Picture layers (decorate <$> output)
  where
    decorate frame = frame {frameOverlay = frameOverlay frame ++ [OverlayBatch Nothing ink]}
    (cx,cy,s) = D.bounds size
    (left,right,_) = D.rail size
    current = shotLens (D.shot (D.currentFrame editor))
    fraction = fromRational (D.playhead editor / duration)
    mark = left + fraction * (right-left)
    time t = left + t / 20 * (right-left)
    tintWith r g b a = Color r g b (a * D.opacity editor)
    shadow = tintWith 0.008 0.045 0.067 0.78
    pearl = tintWith 0.96 1 0.94 0.98
    dim = tintWith 0.54 0.77 0.82 0.66
    bright = tintWith 0.38 1 0.84 1
    gold = tintWith 1 0.77 0.39 1
    cues = Set.fromList
      [(round (fromRational (S.cueTime cue / duration) * (right-left)) :: Int, S.cueTick cue == Nothing)
       | cue <- S.takeCues (D.movie editor)]
    cueMark (i,camera) =
      let x = left + fromIntegral i
          y = cy + (if camera then 9 else -9)*s
      in line (if camera then pearl else bright) (1.2*s) (x,y-s) (x,y+s)
    ink =
      pill shadow (cx,cy) (327*s) (20*s)
      ++ pill shadow (cx,cy-42*s) (98*s) (16*s)
      ++ line dim (1.5*s) (left,cy) (right,cy)
      ++ line bright (2.4*s) (left,cy) (mark,cy)
      ++ concat [line dim (0.95*s) (time t,cy-4*s) (time t,cy+4*s) | t <- [1..19]]
      ++ concat [diamond gold (time t,cy) (3.4*s) | t <- [5,10,15]]
      ++ concatMap cueMark (Set.toList cues)
      ++ disc shadow (mark,cy) (7*s)
      ++ disc pearl (mark,cy) (4.4*s)
      ++ concatMap glyph (D.controls size)
    glyph (button,x,y) = hover ++ symbol
      where
        hot = D.buttonAt size (D.pointer editor) == Just button
        active = button == D.Angle current
        hover | hot || active = disc (tintWith 0.12 0.56 0.55 0.64) (x,y) (14*s)
              | otherwise = []
        tint | active = bright
             | hot = pearl
             | otherwise = tintWith 0.83 0.91 0.94 0.9
        at a b = (x+a*s,y+b*s)
        stroke a b = line tint (1.85*s) a b
        symbol = case button of
          D.Transport
            | D.paused editor -> triangle pearl (at (-4) (-8)) (at 8 0) (at (-4) 8)
            | otherwise -> concat [line pearl (3*s) (at p (-6)) (at p 6) | p <- [-3,3]]
          D.Shutter ->
            ring tint (x,y) (9*s) (1.6*s)
            ++ disc (if D.flashing editor > 0 then gold else pearl) (x,y) ((5.4+6*D.flashing editor)*s)
          D.Angle lens ->
            let a = case lens of Chase -> 0; Orbit -> 0.8; Reverse -> pi; Side -> pi/2; Follow -> 0
                wing p q = at (p*cos a-q*sin a) (q*cos a+p*sin a)
                chevron h = stroke (wing (-7) (3+h)) (wing 0 (h-3))
                         ++ stroke (wing 0 (h-3)) (wing 7 (h+3))
            in case lens of
              Orbit -> ring tint (x,y) (7*s) (1.45*s) ++ disc bright (at 5 (-5)) (2.8*s)
              Follow -> chevron (-2.6) ++ chevron 2.6
              _ -> chevron 0
          D.Timeline -> []

pill :: Color -> Point -> Float -> Float -> Ink
pill color (x,y) half radius =
  line color (2*radius) (a,y) (b,y) ++ arc a (pi/2) ++ arc b (-pi/2)
  where
    a = x-half+radius
    b = x+half-radius
    arc at start = concat [triangle color (at,y) (p i) (p (i+1)) | i <- [0::Int ..11]]
      where
        p i = let t = start+fromIntegral i*pi/12 in (at+radius*cos t,y+radius*sin t)

disc, diamond :: Color -> Point -> Float -> Ink
disc color center radius = ring color center radius radius
diamond color (x,y) r = quad color (x-r,y) (x,y-r) (x+r,y) (x,y+r)

ring :: Color -> Point -> Float -> Float -> Ink
ring color (x,y) radius width =
  concat [segment i | i <- [0::Int ..23]]
  where
    p i r = let t = fromIntegral i*pi/12 in (x+r*cos t,y+r*sin t)
    segment i | width >= radius = triangle color (x,y) (p i radius) (p (i+1) radius)
              | otherwise = quad color (p i radius) (p (i+1) radius)
                               (p (i+1) (radius-width)) (p i (radius-width))

line :: Color -> Float -> Point -> Point -> Ink
line color width (x,y) (a,b) =
  quad color (x+ox,y+oy) (a+ox,b+oy) (a-ox,b-oy) (x-ox,y-oy)
  where
    dx = a-x
    dy = b-y
    scale = 0.5 * width / max 0.001 (sqrt (dx*dx+dy*dy))
    ox = -dy * scale
    oy = dx * scale

quad :: Color -> Point -> Point -> Point -> Point -> Ink
quad color a b c d = triangle color a b c ++ triangle color a c d

triangle :: Color -> Point -> Point -> Point -> Ink
triangle color a b c = map (\(x,y) -> Vertex x y 0 0 0 color) [a,b,c]
