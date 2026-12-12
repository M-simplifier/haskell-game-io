module Actor.Portrait (portrait) where

import Actor.Form
import GameIO.Graphics

-- The eye line is the origin. The profile sets both the planes of the face
-- and the places where the eyelids must meet as they close.
profile :: Float -> Vec3
profile h = curve sections
  where
    curve ((a,p):rest@((b,q):_))
      | h <= b = between p q ((h-a)/(b-a))
      | otherwise = curve rest
    curve _ = Vec3 0.01 (-0.01) 0.01
    -- height, front, back, half breadth
    sections =
      [ (-10.5, Vec3 7.2 7.1 0.08)
      , (-10.3, Vec3 7.87 6.1 1.42)
      , (-9.8, Vec3 8.35 4.45 2.58)
      , (-8.9, Vec3 8.56 2.2 3.85)
      , (-7.9, Vec3 8.55 (-0.8) 4.95)
      , (-7.4, Vec3 8.74 (-2.7) 5.4)
      , (-6.6, Vec3 8.87 (-5.3) 6)
      , (-5.7, Vec3 8.93 (-6.6) 6.5)
      , (-4.5, Vec3 9.07 (-7.5) 7)
      , (-3.2, Vec3 9.25 (-8.6) 7.5)
      , (-1.7, Vec3 9.28 (-9.7) 7.82)
      , (0.3, Vec3 9.18 (-10.5) 7.92)
      , (2.2, Vec3 9.53 (-10.9) 7.93)
      , (4.3, Vec3 9.47 (-10.75) 7.79)
      , (6, Vec3 8.99 (-10.22) 7.35)
      , (8.6, Vec3 7.62 (-8.6) 6.2)
      , (10, Vec3 5.7 (-6.6) 4.9)
      , (11.3, Vec3 2.9 (-3.8) 2.3)
      , (11.9, Vec3 0.01 (-0.01) 0.01)
      ]

sq :: Float -> Float
sq x = x*x

face :: Float -> Float -> Vec3
face a y = Vec3 (blend back front ((1+cos a)/2) + bridge + lip) y (breadth*sin a)
  where
    Vec3 front back breadth = profile y
    gaussian w z = exp (negate (sq (a/w) + sq z))
    bridge = 1.65*gaussian 0.145 ((y+3.85)/(if y < -3.85 then 0.48 else 2.08))
           + 0.36*gaussian 0.21 ((y+4.32)/0.36)
    lip = 0.51*gaussian 0.19 ((y+6.22)/0.36) + 0.42*gaussian 0.18 ((y+6.84)/0.33)

portrait :: [Patch]
portrait = complexion : mouth ++ cap : fringe ++ concatMap side [-1,1]
  where
    side s = eye s ++ ear s ++ locks s
    angle u = tau*(u-0.5)
    height v = blend (-10.5) 11.9 v
    complexion = surface 128 92 (\u v -> face (angle u) (height v)) pigment (\_ _ -> Vec2 0 0)
    pigment u v =
      let a = abs (angle u)
          y = height v
          flushed = exp (negate (sq ((a-0.65)/0.39) + sq ((y+2.42)/1.61)))
          rouge = exp (negate (sq (a/0.23) + sq ((y+4)/0.73)))
          shadow = smooth 0.4 2.4 a + 0.7*smooth 1.4 5.4 y
      in tint (1-0.16*shadow) $ swatch Complexion 0.99 (0.76-0.17*flushed-0.11*rouge)
                                               (0.61-0.08*flushed-0.05*rouge)
    -- A small lift at the corners as the hand opens.
    mouth =
      [ surface 32 6 (lipSurface dx heightAt) (\_ _ -> colour)
          (\u _ -> Vec2 0 (0.43*sq (2*u-1)))
      | (colour,dx,heightAt) <-
          [ (swatch Lips 0.54 0.13 0.19,0.11,\t v -> v*(0.27+0.07*sin (abs t*8)))
          , (swatch Lips 0.91 0.35 0.32,0.105,\_ v -> -0.58*v)
          , (swatch Lips 0.24 0.042 0.089,0.20,\_ v -> (v-0.5)*0.22)
          , (swatch Lips 1 0.74 0.52,0.16,\_ v -> -0.44+0.08*v)
          ] ]
      ++ [line (swatch Complexion 0.61 0.25 0.2) 0.057 $ \u ->
          face (s*(0.066+0.091*u)) (-4.49+0.056*sin (u*pi)) `plus` Vec3 0.08 0 0
         | s <- [-1,1]]
    lipSurface dx heightAt u v =
      let t = 2*u-1
          y = -6.48-0.12*t*t + heightAt t v*(1-t*t)
      in face (0.25*t) y `plus` Vec3 dx 0 0

-- Upper and lower contours share a resting line. The vertex stores the
-- displacement back to it, so the lashes stay attached throughout a blink.
eye :: Float -> [Patch]
eye s =
  [ band (swatch Cornea 1 0.93 0.88) 0.12 0 1 $ \t v -> blend (low t) (high t) v
  , band ink 0.28 (-0.01) 1.19 $ \t v ->
      high (min 1 t) + max 0 (t-1)*2.6 + (v-0.15)*width t
  , band (swatch Liner 0.29 0.094 0.12) 0.22 0.22 1 $ \t v ->
      low t + (v-0.5)*0.18*sin (pi*st 0.22 1 t)
  , band (swatch Liner 0.47 0.21 0.21) 0.15 0.09 0.93 $ \t v ->
      high t + 0.58 + v*0.088*sin (pi*st 0.09 0.93 t)
  , grid 22 4 $ \u v ->
      let y = 2.45+0.58*sin (pi*u)-0.36*u+0.36*v*(1-u*u)
      in VertexWithNormal (relief (1.12*u-0.07) y 0.12) (Vec2 u v)
           (swatch Liner 0.145 0.058 0.097) eyePlane
  ] ++ [ band ink 0.31 a (a+0.18) $ \t v ->
           let u = (t-a)/0.18
           in high a + 0.13 + 0.44*u*u + 0.16*(1-u)*v
         | a <- [0.80,0.90] ]
  where
    eyePlane = Vec3 0.77 0.11 (s*0.63)
    st a b x = (x-a)/(b-a)
    arc t = max 0 (sin (pi*t)) ** 0.73
    low t = -0.58+0.37*t-0.47*arc t
    high t = -0.58+0.37*t+1.14*arc t
    rest t = -0.58+0.37*t-0.27*arc t
    width t = (0.12+0.43*t)*(1-smooth 0.91 1.19 t)
    relief t y d = face (s*(0.17+0.609*t)) y `plus` Vec3 d 0 (s*d*0.5)
    band colour dx a b ordinate = grid 26 8 $ \u v ->
      let t = blend a b u
          y = ordinate t v
          offset = dx + 0.17*arc t
          p@(Vec3 x _ _) = relief t y offset
          close = rest t
          Vec3 cx _ _ = relief t close offset
          k = case colour of Color _ _ _ tag -> tag
          movement = Vec2 (cx-x) (close-y+(v-0.5)*if k == finishCode Cornea then 0 else 0.21)
      in VertexWithDetails p (Vec2 t y) colour eyePlane movement

ear :: Float -> [Patch]
ear s =
  [ oval (Vec3 (-0.82) (-1.43) (7.88*s)) (Vec3 1.33 2.21 0.81) skin
  , oval (Vec3 (-0.78) (-1.4) (8.43*s)) (Vec3 0.94 1.54 0.36) (swatch Complexion 0.73 0.32 0.29)
  , line skin 0.19 $ \t -> Vec3 (-0.7+0.65*cos (4.1*t)) (-1.35+1.21*sin (4.1*t)) (s*8.77)
  , oval (Vec3 (-0.42) (-3.03) (s*8.76)) (Vec3 0.42 0.42 0.36) gold
  , line gold 0.104 $ \t -> Vec3 (-0.47+0.78*cos (tau*t)) (-3.94+0.93*sin (tau*t)) (s*9.13)
  , surface 18 16
      (\u v -> let r = 0.61*(1-v)*max 0 (sin (pi*v))**0.4
               in Vec3 (-0.51+r*cos (tau*u)) (-7.02+2.25*v) (s*9.13+r*sin (tau*u)))
      (\_ v -> swatch Pendant (0.41+0.57*v) 0.84 1.02)
      (\_ v -> Vec2 (0.87*(1-v)) 0)
  ]

cap :: Patch
cap = surface 80 28 path dye (\_ _ -> Vec2 0 0)
  where
    path u v =
      let a = tau*(u-0.5)
          base = blend 0.31 (-0.78) (smooth 0.39 1.67 (abs a))
          b = blend base (pi/2) v
      in Vec3 (-0.83+11.35*cos a*cos b) (0.1+13.16*sin b) (9.66*sin a*cos b)
    dye u v = tint (0.84+0.32*v+0.1*sin (tau*(23*u+v))) hair

-- Every lock carries a flexion coefficient. The same wind passes through
-- all of them, reaching the tips a little after it reaches the shoulders.
lock :: Float -> Float -> Float -> Float -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> Patch
lock width depth lengthScale tone p q r s =
  sweep 25 10 (Vec3 1 0 0) (bezier p q r s) section pigment (\t -> Vec2 (lengthScale*t*t) 0)
  where
    section t = let w = (0.29+0.74*sin (pi*t))*(1-t**5) in (w*width,w*depth)
    pigment t v = tint (tone*(1.06-0.21*t+0.062*cos (tau*(5*v+t)))) hair

fringe :: [Patch]
fringe =
  [ lock 1.5 2.2 0.04 1.38 (Vec3 2.4 12.5 (-2.1)) (Vec3 8.5 11 (-1))
      (Vec3 12.4 5.4 2) (Vec3 8.02 1.19 6.5)
  , lock 0.96 1.24 0.08 1.44 (Vec3 4.5 10.8 (-1.4)) (Vec3 11.7 8 2)
      (Vec3 12.17 4.03 1.1) (Vec3 9.52 0.82 4.95)
  , lock 1.98 2.58 0.03 1.18 (Vec3 4 11.08 (-3.4)) (Vec3 10.04 9 (-1))
      (Vec3 12.32 3.83 (-4.36)) (Vec3 8.6 0.31 (-6.7))
  , lock 0.31 0.48 0.12 1.42 (Vec3 8.2 9 (-1.45)) (Vec3 11.7 6.4 (-1.6))
      (Vec3 11.94 2.5 (-0.13)) (Vec3 10.07 (-1.66) (-2.6))
  , lock 0.49 0.62 0.15 1.32 (Vec3 6.6 9.82 3.61) (Vec3 11.15 7.33 3.9)
      (Vec3 10.33 2.18 5.72) (Vec3 7.1 (-0.24) 7.12)
  ]

locks :: Float -> [Patch]
locks s =
  [ lock 2.61 1.96 0.24 1.14 (p 3.7 11.38 2.4) (p 9.53 8.4 7.2)
      (p 3.07 1.1 9.4) (p 0.51 (-7.86) 8.05)
  , lock 1.12 0.94 0.4 1.31 (p 6.63 7.37 4.33) (p 6.12 3.05 8.49)
      (p 1.12 (-6.47) 9.53) (p 4.59 (-10.97) 7)
  , lock 0.29 0.29 0.5 1.02 (p 6.42 6.47 6.1) (p 6.28 0.8 9.65)
      (p 3.81 (-4.7) 7.73) (p 6.74 (-8.37) 6.24)
  , lock 2.18 1.2 0.36 1.14 (p 1.62 10.4 5) (p 3.33 7.22 9.9)
      (p (-6) (-1.5) 10.06) (p (-4.7) (-9.15) 8.9)
  , lock 1.66 0.74 0.7 1.49 (p (-1) 9.39 6.42) (p (-5.28) 5.34 10.33)
      (p (-1.86) (-6.36) 10.27) (p (-11) (-14.82) 8.2)
  ] ++ [lock (3.3-0.23*i) (2.26-0.12*i) (0.8-0.07*i) (0.93+0.068*i)
         (p (-5.44+0.62*i) (11.45-0.51*i) (i*1.19))
         (p (-17.5+1.36*i) (4.8-0.22*i) (i*1.88))
         (p (-6.7+i*0.54) (-13.18+0.8*i) (i*2.1))
         (p (-22.83+i*2.32) (-15.32-2.94*sin (2*i+s)) (i*1.92+0.34*s))
       | i <- [0..5] ]
    ++ [lock 0.162 0.127 (0.87+0.089*i) (1.35+0.25*i)
         (p (-6.63) 8.26 (3.7+i)) (p (-13.81) (5.41-i*1.6) (8.57+i))
         (p (-6.86-i*2.73) (-10.5-2.39*i) (9.89+i*0.72)) (p (-25.6+i) (-18.3-i) (8+i))
       | i <- [0..2] ]
    ++ [lock 0.27 0.22 (0.86+0.09*i) 1.62
         (p (-9.54) 6.48 (3.1+i)) (p (-19+i) (-1) (4.9+i*2))
         (p (-10.9) (-11.2) (8.34+i*1.7)) (p (-26+i*2) (-11-i*2.6) (6.3+i))
       | i <- [0..2] ]
  where p x y z = Vec3 x y (s*z)
