module Actor.Costume (costume) where

import Actor.Blocking (Part(..), palmDepth)
import Actor.Form
import Actor.Portrait (portrait)
import GameIO.Graphics

costume :: Part -> [Patch]
costume Portrait = portrait
costume Bodice = bodice
costume Skirt = skirt
costume ReachUpper = upper
costume ReachLower = lower
costume Hand = hand
costume RestUpper = upper
costume RestLower = lower
costume Case = satchel

navy, leather, seam, wine, red, sock :: Color
navy = swatch Wool 0.097 0.122 0.19
leather = swatch Wool 0.245 0.089 0.093
seam = swatch Wool 0.36 0.21 0.153
wine = swatch Knit 0.53 0.021 0.076
red = swatch Knit 0.85 0.055 0.11
sock = swatch Wool 0.17 0.128 0.18

-- Horizontally cut ellipses. Each panel is continuous around its seam.
panel :: Color -> [(Float, Float, Float, Float)] -> [Patch]
panel colour = zipPanels
  where
    zipPanels ((y,x,a,b):more@((h,i,c,d):_)) =
      solid 40 2 colour (\u v -> Vec3 (blend x i v+blend a c v*cos (tau*u))
        (blend y h v) (blend b d v*sin (tau*u))) : zipPanels more
    zipPanels _ = []

bell :: Float -> Float -> Float -> Float
bell centre width x = let t = (x-centre)/width in exp (negate (t*t))

fixed :: Float -> Float -> Vec2
fixed _ _ = Vec2 0 0

button :: Vec3 -> Float -> [Patch]
button p r =
  [ oval p (Vec3 (1.16*r) (1.16*r) (1.16*r)) seam
  , oval (p `plus` Vec3 0 (0.18*r) (0.32*r)) (Vec3 r r r) gold
  ]

bodice :: [Patch]
bodice =
  [ surface 76 42 (\u v -> coat 0 (u*tau) (blend 96 141 v)) dye fixed
  , line seam 0.127 (\u -> coat 0.07 0.36 (blend 100 128 u))
  , line (tint 1.27 paint) 0.068 (\u -> coat 0.08 0.38 (blend 100 128 u))
  ] ++ panel (swatch Complexion 0.625 0.341 0.306)
    [(136,0,6.2,6.2),(143,0,5,4.8),(149,0.55,4.94,4.9),(152,0.5,5.1,5.3)]
  ++ panel seam [(96.3,0,12.65,15.63),(101.49,0,12.65,15.63)]
  ++ panel paint [(96.77,0,12.72,15.75),(101.02,0,12.72,15.75)]
  ++ [ oval (Vec3 12.81 99.12 0) (Vec3 0.51 2.69 3.68) gold
     , oval (Vec3 13.08 99.12 0) (Vec3 0.49 2.13 3.11) seam
     , line gold 0.21 $ between (Vec3 13.67 99.12 0) (Vec3 13.67 99.12 3.8)
     ]
  ++ concat [button (coat 0.12 (s*0.232) y) 0.84 | s <- [-1,1], y <- [106,114.1,121.5]]
  ++ concatMap lapel [-1,1] ++ scarf
  where
    coat extra a y =
      let curve = bell 122.9 9.8 y
          shoulder = bell 133.7 11.2 y
          roll = 0.19*sin (6*a+0.38*y)+0.2*sin (11*a+0.13*y)
          taper = smooth 136.2 142 y
          depth = 11.24+1.76*curve-4.16*taper+extra+roll
          breadth = 14.54+3.44*shoulder-6*taper+extra+roll
      in Vec3 (1.55*curve+depth*cos a) y (breadth*sin a)
    dye u v =
      let shade = 0.34*bell 0.88 0.17 v + 0.12*bell 0.13 0.047 v
          dart = 0.061*sin (u*tau*7+v*5)
      in tint (1-shade+dart) paint
    lapel s =
      let turnback u v =
            let y = 121.41+16.9*u+v*(1.44+1.2*u)
                theta = u*(0.23+0.56*v)+v*0.13
            in coat (0.42+0.62*sin (pi*v)+0.76*u*v) (s*theta) y
      in [ solid 32 9 (tint 1.06 paint) turnback
         , line (tint 0.74 seam) 0.14 (\u -> turnback u 1)
         , line (tint 1.26 paint) 0.072 (\u -> turnback u 0.93)
         ]

scarf :: [Patch]
scarf =
  [ surface 72 15 (collar q) (rib c) fixed
  | (c,q) <- [(wine,0),(red,1),(tint 0.86 red,1.83)] ]
  ++ [ oval (Vec3 (-7.74) 139 7.11) (Vec3 5.12 4.49 4.19) wine
     , oval (Vec3 10.38 135.79 5.7) (Vec3 1.42 1.54 1.54) gold
     , oval (Vec3 11.08 135.94 6.26) (Vec3 0.93 0.93 0.93) enamel ]
  ++ concatMap train [(red,0),(wine,1)]
  where
    collar q u v =
      let a = tau*u
          r = 7.68+3.17*sin (v*pi)+0.65*cos (a*3+q)-4.29*v**6+0.18*cos (25*v+4*a)
          y = 133.93+3.12*q+6.61*v-2.21*cos a+1.52*sin (a+q)
      in Vec3 (1.42+r*cos a) y (r*1.13*sin a)
    rib c u v = tint (0.79+0.17*sin (pi*v)+0.11*cos (25*v+2*tau*u)-0.25*smooth 0.68 1 v) c
    train (c,q) = surface 84 15 (tailAt q) (stripe c) (flex q)
      : [sweep 9 5 (Vec3 0 0 1)
          (\t -> tailAt q 1 v `plus` Vec3 (-t*(4.1+1.11*sin (v*59))) (-2.52*t*t) (0.81*t))
          (\t -> let r = 0.22*(1-0.64*t) in (r,r))
          (\_ _ -> c) (\_ -> flex q 1 v)
        | i <- [0..10::Int], let v = fromIntegral i/10]
    tailAt q t v =
      let path = bezier (Vec3 (-8) 139 7) (Vec3 (-27) (127+8*q) (17-13*q))
                   (Vec3 (-49) (151-19*q) (18-9*q)) (Vec3 (-73+15*q) (121-19*q) (13-12*q)) t
          w = (v-0.5)*(10.32-q*1.37)
          a = 0.6*sin (8*t+q)
      in path `plus` Vec3 (w*0.35+1.6*t**8*sin (pi*v)) (w*cos a) (w*sin a+1.39*sin (tau*v))
    stripe c u v
      | u > 0.86 && u < 0.885 = swatch Knit 0.93 0.49 0.16
      | u > 0.923 && u < 0.936 = swatch Knit 0.96 0.61 0.37
      | v == 1 || v == 0 = tint 0.71 c
      | otherwise = tint (0.93+0.11*cos (tau*v)) c
    flex q t _ = Vec2 ((2.73-0.49*q)*t**1.36) q

skirt :: [Patch]
skirt =
  [ surface 88 25 (flare 0) (shadow paint) bend
  , surface 88 19 (flare 1) (shadow navy) bend
  , surface 88 2 edging (\_ _ -> seam) (\u v -> bend u (hemWidth v))
  ] ++ concatMap leg [-1,1] ++ concatMap pocket [-1,1]
  where
    hemWidth v = 0.019+v*0.011
    edging u v =
      let a = tau*u
      in flare 0 u (hemWidth v) `plus` Vec3 (0.16*cos a) 0 (0.16*sin a)
    flare inside u v =
      let a = tau*u
          t = 1-v
          fall = t**1.63
          fold = fall*(1.66*sin (a*9+v)+1.18*cos (a*5-0.4*v))
          hem = fall*(2.25*sin (3*a)+1.53*sin (7*a)+1.83*cos a)
          x = -10.5*fall + (11.8+14.3*fall+fold-4*inside)*cos a
          y = 99-t*(42+9*inside)+hem
          z = (14.76+9.27*fall+fold-4.7*inside)*sin a
      in Vec3 x y z
    shadow c u v = tint (0.9+0.09*v+0.09*(1-v)*sin (9*tau*u+v)) c
    bend u v = Vec2 ((0.45-0.31*cos (tau*u))*(1-v)*(1-v)) 0
    pocket :: Float -> [Patch]
    pocket s =
      let patch u v =
            let a = 0.258-0.097*u
                b = 0.56+0.085*u+0.066*v
                outside = if s < 0 then 1-a else a
            in (outside,b)
          whereOnCoat u v =
            let (a,b) = patch u v
            in flare 0 a b `plus` Vec3 (0.52*cos (tau*a)) 0 (0.52*sin (tau*a))
      in [ surface 18 6 whereOnCoat (\_ _ -> tint 0.73 paint)
             (\u v -> uncurry bend (patch u v))
         ]
    leg s =
      let x = -5*s
          z = 8.1*s
          boot c shape = map (offsetLeg z) (panel c shape)
          offsetLeg dz shell = translatePatch (Vec3 0 0 dz) shell
      in boot sock [(13,x,3.37,3.5),(27,x,4.78,4.33),(36,x+0.78,5.43,5)
                   ,(45,x+3.03,5.18,5.2),(66,x,7.61,6.76)]
      ++ boot leather [(2,x,4.65,4.34),(8,x,4.88,4.48),(13,x,4.41,4.16)
                      ,(16.6,x,4.68,4.52),(17.23,x,4.56,4.57)]
      ++ boot seam [(11.6,x,4.62,4.31),(13.52,x,4.62,4.31)]
      ++ boot navy [(0,x-0.27,4.72,4.29),(2.76,x-0.27,4.75,4.38)]
      ++ [ solid 36 23 leather $ \u v ->
             let g = pi*(v-0.5)
                 t = cos (tau*u)*cos g
                 arch = 1-smooth 0 0.81 t
                 height = 3.86+1.67*arch
             in Vec3 (x+6+11.9*t) (4.16+1.84*arch+height*sin g) (z+4.87*sin (tau*u)*cos g)
         , oval (Vec3 (x+7.91) 1.21 z) (Vec3 10.16 1.21 4.96) navy
         , oval (Vec3 (x+1) 12.63 (z+s*4.31)) (Vec3 1.21 1.23 0.48) gold
         , line seam 0.19 (\u -> Vec3 (x+7.61+10.41*cos (tau*u)) (2.17+0.46*sin (pi*u))
               (z+4.94*sin (tau*u)))
         ]

-- The two halves of a sleeve overlap in a rounded elbow, with the deepest
-- crushed folds just either side of the joint.
upper, lower :: [Patch]
upper =
  [ surface 54 62 (\u v -> shell 0 (tau*u) (blend (-6.52) 35.02 v)) dye fixed
  , line seam 0.093 (\u -> shell 0.06 (tau*u) (3.1+0.77*cos (tau*u)))
  , line (tint 1.21 paint) 0.102 (\u -> shell 0.11 (tau*u) (3.41+0.77*cos (tau*u)))
  ] ++ concatMap strap [-1,1]
  where
    shell extra a y =
      let rolled = smooth (-6.55) 1.12 y
          cap = sqrt (max 0 (1- (max 0 (1.12-y)/7.69)**2))
          elbow = sqrt (max 0 (1- (max 0 (y-28.69)/6.36)**2))
          crush = 0.49*bell 24.91 4.32 y*sin (1.55*y+3.21*sin a)
          drape = 0.16*sin (7*a+y*0.27)+0.18*cos (3*a-0.13*y)
          radius = (7.76-1.42*smooth 2 24 y+crush+drape*rolled+extra)*cap*elbow
      in Vec3 (radius*cos a) y (radius*0.965*sin a)
    dye u v = tint (0.94+0.059*cos (7*tau*u+8*v)-0.133*bell 0.81 0.097 v) paint
    strap s =
      let tab u v = shell 0.33 (s*pi/2+0.31*(v*2-1)) (blend (-4.52) 3.4 u)
      in [ solid 16 8 (tint 0.82 paint) tab
         , line seam 0.11 (\u -> tab u 0)
         , line seam 0.11 (\u -> tab u 1)
         ] ++ button (tab 0.793 0.5) 0.78
lower =
  [ surface 54 48 shell dye fixed ]
  ++ panel seam [(17.32,0,5.94,5.89),(20.36,0,5.94,5.89)]
  ++ panel (tint 0.96 paint) [(17.7,0,5.99,5.94),(20.02,0,5.99,5.94)]
  ++ panel seam [(22.28,0,5.62,5.56),(22.74,0,5.62,5.56),(22.84,0,2.98,2.91)]
  ++ panel navy [(22.8,0,4.29,4),(24.7,0,4.02,3.88),(24.76,0,0.36,0.36)]
  ++ [oval (Vec3 0 25.2 0) (Vec3 2.34 2.11 2.42) (tint 0.81 skin)]
  ++ concat [button (Vec3 0 18.72 (5.87*s)) 0.87 | s <- [-1,1]]
  where
    shell u v =
      let a = tau*u
          y = blend (-0.2) 22.71 v
          bunch = 0.33*bell 4.12 3.26 y*sin (2.05*y+1.78*cos a)
          ripple = 0.18*sin (5*a+0.31*y)+0.14*cos (7*a-y*0.14)
          r = 6.03+0.42*bell 4 3.8 y-0.86*smooth 3.7 16 y+0.4*smooth 16 21 y
            + bunch+ripple*(1-v)
      in Vec3 (r*cos a) y (r*0.978*sin a)
    dye u v = tint (0.87+0.14*v+0.045*cos (7*tau*u-3*v)) paint

-- The wrist bends clear of the glass. At full extension every finger pad,
-- irrespective of its length and width, meets the same tangent plane.
hand :: [Patch]
hand =
  [ solid 40 23 skin palm
  , oval (Vec3 1.82 4.75 2.91) (Vec3 1.18 2.56 1.76) skin
  , sweep 24 12 (Vec3 1 0 0) thumb
      (\t -> let r = (1.17-0.34*t)*roundTip 0.13 t in (r,r))
      (\t _ -> tint (0.96+0.06*t) skin) (const (Vec2 0 0))
  , surface 9 8 thumbNail (\_ _ -> nailPolish) (\_ _ -> Vec2 0 0)
  ] ++ concatMap finger [(2.84,4.57,16.74,0.87),(0.91,1.46,17.76,0.91)
                        ,(-0.94,-1.51,16.55,0.85),(-2.86,-4.82,14.66,0.73)]
  where
    signed a = signum a*abs a**0.66
    palm u v =
      let a = tau*u
          width = 2.72+1.31*sin (v*2.33)
          y = blend (-1.25) (9.13-1.1*abs (sin a)) v
          height = 1.76-0.89*v
          x = 0.07+(palmDepth-1.27)*smooth (-0.14) 9.57 y
      in Vec3 (x+height*signed (cos a)) y (width*signed (sin a))
    thumb = bezier (Vec3 1.73 3.87 3.32) (Vec3 1.84 6.93 5.74)
              (Vec3 3.06 7.13 7.47) (Vec3 3.45 10.67 7.78)
    thumbNail u v = thumb (0.761+0.177*v) `plus` Vec3 (-0.89) 0 (0.76*(u-0.5))
    nailPolish = swatch Fingertip 0.84 0.28 0.25
    roundTip radius t = let n = max 0 ((t-1+radius)/radius) in sqrt (max 0 (1-n*n))
    finger (root,tip,h,width) =
      let path t = Vec3 (blend 2.27 (palmDepth-flesh t) (smooth 0 0.83 t))
                         (blend 6.8 h t) (blend root tip (t*0.83+t*t*0.17))
          flesh t = width*(1.02-0.18*t+0.03*sin (5*pi*t))
          radius t = let r = flesh t*roundTip 0.093 t in (r,r)
          curl t = Vec2 (3.81*t*t) (-2.26*t*t*t)
          colour t _ = swatch Fingertip 1.03 (0.75-0.095*t) (0.62-0.11*t)
          nail u v =
            let t = 0.794+0.153*v
                (r,_) = radius t
            in path t `plus` Vec3 (-r-0.026+0.093*(u-0.5)*(u-0.5)) 0
                 ((u-0.5)*width*1.27*(0.67+0.37*sin (v*pi)))
      in [ sweep 28 12 (Vec3 1 0 0) path radius colour curl
         , surface 9 8 nail (\_ _ -> nailPolish) (\_ v -> curl (0.794+0.153*v)) ]
         ++ [ sweep 4 12 (Vec3 1 0 0) (\t -> path (0.213+t*0.082)) (\_ -> (0.921,0.921))
                (\_ _ -> swatch Fingertip 1 0.69 0.262) (\t -> curl (0.213+t*0.082))
            | root < 0 && root > -2 ]

-- A second, load-bearing hand. The two loops come together inside
-- the fist and splay towards the four brass fittings.
satchel :: [Patch]
satchel =
  [ solid 32 23 skin backOfHand
  , sweep 18 11 (Vec3 0 0 1) thumb thumbRadius (\t _ -> tint (1-0.13*t) skin) (const (Vec2 0 0))
  , oval (Vec3 3.06 (-7.48) 2.04) (Vec3 0.74 0.76 0.22) (swatch Complexion 0.97 0.51 0.42)
  ] ++ [ digit x | x <- [-2.73,-0.94,0.94,2.72] ]
    ++ [ line leather 0.76 (loop s) | s <- [-1,1] ]
    ++ [ caseBody leather (-38) (-14) 0
       , caseBody (tint 1.36 leather) (-23.8) (-14.1) 0.34
       , caseBody seam (-15.31) (-14.6) 0.61
       , caseBody seam (-37.22) (-36.59) 0.44
       , oval (Vec3 0 (-22) 5.99) (Vec3 1.93 2.41 0.52) gold
       , oval (Vec3 0 (-22.11) 6.34) (Vec3 1.09 1.34 0.31) leather
       , line gold 0.31 (between (Vec3 (-0.43) (-21.93) 6.61) (Vec3 0.43 (-21.93) 6.61))
       , solid 44 6 (tint 0.56 leather) $ \u v ->
           Vec3 (17.2*roundCorner (cos (tau*u))*v) (-14.25) (5.24*roundCorner (sin (tau*u))*v)
       ]
    ++ concatMap strap [-1,1]
    ++ luggageTag
  where
    backOfHand u v =
      let t = tau*u
          a = 2.11+1.61*smooth 0.04 0.72 v
          b = 1.67+0.37*sin (v*pi)-0.61*smooth 0.71 1 v
          x = 0.28*v+a*cos t
          y = 0.76-7.46*v+0.47*v*sin t
          z = 0.32+0.93*v+b*sin t
      in Vec3 x y z
    thumb = bezier (Vec3 1.14 (-1.9) 0.17) (Vec3 4.78 (-3.48) 0.84)
              (Vec3 5.28 (-6.98) 2.22) (Vec3 2.71 (-7.98) 1.98)
    thumbRadius t =
      let r = (1.46-0.58*t)*sqrt (max 0 (1-t**10))
      in (r,r)
    digit x =
      let reach = if x < -2 then 0.83 else 1
          path = bezier (Vec3 x (-4.56) 1.29) (Vec3 x (-8.14) 3.5)
                    (Vec3 (x-0.21) ((-9.26)*reach) 1.26) (Vec3 (x-0.41) (-8.12) (-1.43))
          radius t = let r = (1.14-0.51*t)*sqrt (max 0 (1-t**8)) in (r,r)
      in sweep 22 12 (Vec3 1 0 0) path radius
           (\t _ -> tint (1-0.39*smooth 0.1 0.87 t) skin) (const (Vec2 0 0))
    loop side u = Vec3 (8.14*cos (pi*u)) (-14.8+7.61*sin (u*pi))
                  (side*(2.56-1.93*sin (u*pi)))
    strap s =
      [ line seam 0.64 (between (Vec3 (s*11.41) (-15) 5.52) (Vec3 (s*11.41) (-37) 5.51))
      , line (tint 1.46 seam) 0.092 (between (Vec3 (s*10.92) (-15.2) 5.96) (Vec3 (s*10.92) (-36.77) 5.96))
      , oval (Vec3 (s*11.41) (-18.56) 6.09) (Vec3 0.52 0.52 0.22) gold
      , oval (Vec3 (s*8.14) (-14.52) 2.5) (Vec3 1.27 0.98 1.21) gold
      ]
    roundCorner t = signum t * abs t**0.26
    caseBody colour bottom top extra =
      solid 46 16 colour $ \u v ->
        let taper = 0.936+0.064*min 1 (7*sin (pi*v))
        in Vec3 ((17.38+extra)*roundCorner (cos (tau*u))*taper) (blend bottom top v)
             ((5.42+extra)*roundCorner (sin (tau*u))*taper)

luggageTag :: [Patch]
luggageTag =
  [ line gold 0.139 $ bezier (Vec3 (-8.1) (-13.4) 2.7) (Vec3 (-8.6) (-12.81) 6.04)
       (Vec3 (-6.74) (-15.7) 6.81) (Vec3 (-6.76) (-17.96) 6.72)
  , solid 16 12 seam (label 0.14)
  , solid 16 12 (swatch Wool 0.91 0.67 0.39) (\u v -> label 0.24 (0.09+u*0.82) (0.07+v*0.86))
  , solid 12 2 red (\u v -> label 0.31 (0.09+0.82*u) (0.75+0.11*v))
  , oval (Vec3 (-6.57) (-18.01) 7.14) (Vec3 0.49 0.48 0.17) gold
  ] ++ [line seam 0.115 $ between (label 0.32 0.22 v) (label 0.32 0.74 v) | v <- [0.38,0.48,0.58]]
  where
    label dz u v =
      let x = (u-0.5)*(4.68-1.61*max 0 (1-4*v))
      in Vec3 (-6.76+x+1.95*v) (-16.9+0.26*x-8.16*v) (6.77+dz+0.52*v)
