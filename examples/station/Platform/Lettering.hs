-- | The lettering is part of the metalwork. Units below are cap heights.
module Platform.Lettering (inscription, numeral, crest) where

import GameIO.Graphics (Color, Vec3(..))
import Platform.Stage

type Pen = (Float, Float)

stroke :: Color -> Float -> [Pen] -> Shape
stroke c thickness points = concat (zipWith line points (drop 1 points))
  where
    line (x,y) (u,v) =
      let d = Vec3 (u-x) (v-y) 0
          n = mul thickness (unit (Vec3 (y-v) (u-x) 0))
      in panel c (Vec3 ((u+x)/2) ((v+y)/2) 0) (d `add` mul (thickness*0.6) (unit d)) n

-- A condensed set of drawn capitals used on the platform and in the cab.
inscription :: Color -> Float -> String -> Shape
inscription c h text = place (\p -> mul h p) $ concat
  [ shift (Vec3 (fromIntegral i * 0.91 - centre) (-0.5) 0)
          (concatMap (stroke c 0.104) (cap letter))
  | (i,letter) <- zip [0::Int ..] text]
  where
    centre = fromIntegral (length text)*0.455-0.15
    cap '1' = [[(0.06,0.75),(0.33,1),(0.33,0)],[(0.08,0),(0.57,0)]]
    cap '2' = [[(0,0.76),(0.06,0.91),(0.2,1),(0.44,1),(0.6,0.85),(0.6,0.68),(0,0),(0.63,0)]]
    cap '3' = [[(0,0.81),(0.082,0.938),(0.19,1),(0.437,1),(0.6,0.85),(0.6,0.69),(0.45,0.51),
                (0.232,0.51),(0.45,0.51),(0.6,0.379),(0.6,0.154),(0.45,0),(0.176,0),(0.01,0.156)]]
    cap 'A' = [[(0,0),(0.3,1),(0.6,0)],[(0.13,0.36),(0.47,0.36)]]
    cap 'E' = [[(0.6,1),(0,1),(0,0),(0.6,0)],[(0,0.49),(0.51,0.49)]]
    cap 'F' = [[(0.6,1),(0,1),(0,0)],[(0,0.52),(0.48,0.52)]]
    cap 'G' = [[(0.6,0.81),(0.46,1),(0.17,1),(0,0.83),(0,0.18),(0.18,0),(0.6,0),(0.6,0.46),(0.31,0.46)]]
    cap 'H' = [[(0,0),(0,1)],[(0,0.49),(0.6,0.49)],[(0.6,0),(0.6,1)]]
    cap 'I' = [[(0.3,0),(0.3,1)],[(0.08,0),(0.52,0)],[(0.08,1),(0.52,1)]]
    cap 'L' = [[(0,1),(0,0),(0.61,0)]]
    cap 'N' = [[(0,0),(0,1),(0.6,0),(0.6,1)]]
    cap 'O' = [[(0,0.2),(0.16,0),(0.45,0),(0.61,0.2),(0.61,0.8),(0.45,1),(0.16,1),(0,0.8),(0,0.2)]]
    cap 'P' = [[(0,0),(0,1),(0.46,1),(0.6,0.85),(0.6,0.61),(0.46,0.49),(0,0.49)]]
    cap 'R' = cap 'P' ++ [[(0.29,0.49),(0.61,0)]]
    cap 'S' = [[(0.59,0.86),(0.46,1),(0.15,1),(0,0.85),(0,0.66),(0.59,0.37),(0.59,0.15),(0.45,0),(0.13,0),(0,0.14)]]
    cap 'T' = [[(0,1),(0.62,1)],[(0.31,1),(0.31,0)]]
    cap 'U' = [[(0,1),(0,0.17),(0.17,0),(0.45,0),(0.62,0.17),(0.62,1)]]
    cap _ = []

numeral :: Color -> String -> Shape
numeral c letters = concat
  [ shift (Vec3 (base+i*0.024) 0 0) (roman a)
  | (i,a) <- zip [0..] letters]
  where
    base = (1-fromIntegral (length letters))*0.012
    flat y = stroke c 0.0045 [(-0.008,y),(0.008,y)]
    serif = flat 0.292 ++ flat 0.365
    roman 'I' = serif ++ stroke c 0.009 [(0,0.292),(0,0.365)]
    roman 'V' = stroke c 0.008 [(-0.011,0.365),(0,0.292),(0.011,0.365)]
    roman _ = stroke c 0.009 [(-0.011,0.365),(0.011,0.292)]
           ++ stroke c 0.005 [(-0.011,0.292),(0.011,0.365)]

-- The winged diamond recurs on the dial and the nose of the express.
crest :: Color -> Float -> Shape
crest c w = place (mul w) $
    stroke c 0.031 [(0,0.156),(0.145,0),(0,-0.156),(-0.145,0),(0,0.156)]
    ++ concat [stroke c 0.023 [(s*(0.177-0.35*y),y),(s*(0.446+0.91*y),y)]
              | s <- [-1,1], y <- [-0.065,0,0.065]]
    ++ ring 4 c (0,0) (0.056,0)
