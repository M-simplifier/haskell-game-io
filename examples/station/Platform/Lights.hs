module Platform.Lights (enamel, stone, silvering, vault, focus, bloom, diffuse, printScene) where

import GameIO.Graphics
import GameIO.Graphics.Aperture (reciprocalDepth)
import GameIO.Graphics.Atmosphere qualified as A
import GameIO.Graphics.Lighting qualified as L
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import Platform.Stage

skyTint :: S.F l Vec3 -> S.F l Vec3
skyTint direction =
  let y = S.y direction
      tailLight = exp (negate (4.6 * abs y))
      haze = S.v3 0.039 0.058 0.18 + S.scale tailLight (S.v3 0.024 0.118 0.191)
      shaft = S.norm (direction - S.unit (S.v3 (-0.25) 0.21 (-1)))
  in haze + S.scale (0.78*exp (-4.1*shaft)) (S.v3 0.18 0.58 0.67)

vault :: Slots -> FragmentShader
vault slots = FragmentShader $
  let d = S.unit (ray slots)
      p = S.v2 (S.x d+0.023*sin ((clock slots)*tau/24)) (S.y d*2.7)
      cloud = 0.54*S.noise2 (p*4) + 0.31*S.noise2 (p*8) + 0.15*S.noise2 (p*17)
  in S.rgba (S.scale (0.6+cloud) (skyTint d)) 1

rail, side :: Slots -> S.F l Vec3
rail = S.xyz . Uniform . alongLine
side = S.xyz . Uniform . normalToLine

-- Art direction uses display-referred colours. Fog and direct lighting are
-- integrated in linear light before returning to the camera's working image.
enamel :: Slots -> UniformSlot -> FragmentShader
enamel slots objectFlag = FragmentShader $
  let p = InterpolatedPosition
      n = S.unit InterpolatedNormal
      v = S.unit ((eye slots)-p)
      base = S.xyz InterpolatedColor
      lamp = S.w InterpolatedColor
      sun = S.unit (S.v3 (-0.54) 0.48 (-0.72))
      sunAmount = 0.5+0.52*S.saturate (S.dot n sun) + 0.22*abs (S.y n)
      warmEdge = S.saturate (S.dot (negate (side slots)) n)
      pigment = S.scale sunAmount base * S.v3 0.72 0.85 1
              + S.scale (warmEdge * (light slots)) (base * S.v3 0.84 0.35 0.12)
      reflected = S.reflect (negate v) n
      fresnel = S.fresnel 0.026 (abs (S.dot v n))
      gleam = S.saturate (S.dot reflected sun) ** 42
      metal = pigment + S.scale (lamp*(0.35*fresnel + gleam)) (S.v3 0.47 0.82 1.07)
      rolling = S.x (Uniform objectFlag)
      trainPaint =
        let railDistance = S.dot p (rail slots)
            strobe = (0.5+0.5*cos (railDistance*1.24))*0.82
            line = exp (-4.7*abs (0.51-S.y p)) + 0.47*exp (-4.3*abs (2.28-S.y p))
            cast = S.scale ((0.18+0.82*strobe)*line) (S.v3 0.18 0.079 0.026)
            rim = S.scale (strobe*(0.19+0.21*abs (S.dot reflected (side slots)))) (S.v3 0.14 0.31 0.58)
        in metal + cast + rim
      windscreen =
        let pos = InterpolatedUV
            streak = 0.5 + 0.5*cos (S.y pos*7.7+S.x pos*1.8)
            shade = S.v3 0.034 0.063 0.118 + S.scale (0.69*S.y pos+0.16*streak) base
            frame = S.coverage (S.roundedBox (S.v2 0.5 0.47) 0.087 (pos-0.5))
        in S.mix (S.v3 0.02 0.031 0.051) shade frame
      cabin =
        let pos = InterpolatedUV
            top = S.smoothstep 0 0.91 (S.y pos)
            dusk = S.v3 0.92 0.387 0.15 + S.scale (0.52*top) (S.v3 0.963 0.68 0.208)
            dawn = S.v3 0.961 0.398 0.394 + S.scale (0.59*top) (S.v3 0.802 0.786 0.592)
            lampGlow = S.mix dusk dawn (moonTime slots)
            margin = S.smoothstep 0 0.15 (0.5-abs (0.5-S.x pos))
            frame = S.coverage (S.roundedBox 0.5 0.072 (pos-0.5))
            pane = S.scale ((0.65+0.35*margin)*S.x base) lampGlow
        in S.mix (S.v3 0.02 0.031 0.051) pane frame
      surface = S.choose (Compare Less lamp (-3.5)) windscreen $
                S.choose (Compare Less lamp (-2.5)) cabin $
                S.branch (Compare Less lamp (-1.5)) porcelain
                  (S.choose (Compare Less lamp 0) base (S.mix metal trainPaint rolling))
      porcelain =
        let q = S.xy p - S.v2 2.06 2.06
            r = S.norm q
            chapter = S.smoothstep 0.262 0.269 r * (1-S.smoothstep 0.403 0.451 r)
            glare = S.smoothstep 0.13 0.22 (S.y q-0.43*S.x q)
            edge = S.smoothstep 0.38 0.45 r
            face = S.mix (S.v3 0.82 0.61 0.4) (S.v3 0.92 0.737 0.467) chapter
            silver = S.mix (S.v3 0.467 0.73 0.93) (S.v3 0.57 0.87 0.99) chapter
            chime = S.smoothstep 12.5 13.3 (clock slots) * (1 - S.smoothstep 13.3 14.1 (clock slots))
            dawn = S.scale (chime*exp (-29*abs (r-0.4*((clock slots)-12.5)))) (S.v3 0.94 0.65 0.246)
        in S.scale (1.26-0.39*edge+0.13*glare) (S.mix face silver (moonTime slots)) + dawn
      mist = S.scale (S.smoothstep 1 16 (S.norm ((eye slots)-p))) (skyTint (negate v))
      air = A.heightFog (0.081+0.042*(wet slots)) 0.21 0.18 (mist*mist) (eye slots) p
      veil = S.scale (1-rolling*S.smoothstep 40 71 (S.norm (p-(eye slots)))) surface
  in S.rgba (sqrt (S.maxE 0 (S.through air (veil*veil)))) (1-rolling)

stone :: Slots -> P.Mat4Slot -> TextureSlot -> TextureSlot -> FragmentShader
stone slots shadowMatrix reflections caster = FragmentShader $
  let p = InterpolatedPosition
      q = S.v2 (S.dot p (rail slots)) (S.dot p (side slots))
      x = S.x q
      y = S.y q
      tiles = (q+S.v2 0.07 1.72)/S.v2 0.65 0.43
      joint = 0.5-abs (S.fract tiles-0.5)
      bevel = S.minE (S.x joint) (S.y joint)
      width = S.maxE 0.001 (S.fwidth bevel)
      grout = S.smoothstep 0 (0.012+width) bevel
      grain = S.noise2 (q*315)
      pools = S.noise2 (q*S.v2 2.3 3.1)*0.67 + 0.24*S.noise2 (q*9) + 0.09*grain
      puddle = (wet slots) * (0.4+0.6*S.smoothstep 0.3 0.58 pools)
      wind = S.noise2 (q*21+S.v2 (0.36*sin ((clock slots)*tau/12)) 0)*0.34 + grain*0.66 - 0.5
      ripple cell =
        let key = S.floorE cell
            age = S.fract ((clock slots)*(22+S.floorE (42*S.noise2 key))/24 + S.noise2 (key+0.34))
            off = S.fract cell - 0.5 - S.scale 0.37 (S.v2 (S.noise2 (key+10.1)-0.5) (S.noise2 (key-8.32)-0.5))
            delta = S.norm off - 0.317*age
            band = exp (-42*abs delta)*cos (delta*74)
            amount = band*(1-age)*S.smoothstep 0.46 0.71 (S.noise2 (key+83))
        in S.scale amount (S.unit off)
      drops = S.scale (puddle*(1-S.smoothstep 3 8 x)) (ripple (q*2.95) + ripple (q*2.147+11.3))
      relief = (1-puddle)*0.041+0.025
      nx = relief*wind + S.x drops*0.056
      nz = relief*(S.noise2 (q*87)-0.5) + S.y drops*0.072
      normal = S.unit (S.v3 nx 1 nz)
      hit = S.Geometry p normal ((eye slots)-p)
      stripe = S.smoothstep (-1.52) (-1.5) y * (1-S.smoothstep (-1.29) (-1.27) y)
      stipple = S.norm (S.fract ((q+S.v2 0 1.5)/0.052)-0.5)
      stud = 1-S.smoothstep 0.113 0.32 stipple
      ochre = S.scale (0.65+0.58*stud) (S.v3 0.62 0.31 0.032)
      colourOfTile = S.mix (S.v3 0.023 0.041 0.083) ochre stripe
      finish = S.Surface colourOfTile (0.6-0.24*puddle) 0.12 0
      glow = S.scale (light slots) (S.mix (S.v3 5.8 2.2 0.43) (S.v3 5.7 2.43 1.67) (moonTime slots))
      pos = S.v3 0 1.59 0 - 2.21*(side slots)
      reflectedLight = L.strip hit (pos + S.scale (travel slots) (rail slots))
                            (pos + S.scale ((travel slots)+57) (rail slots)) glow 2.1
      lightSpace = MatrixVector (P.uniformMat4 shadowMatrix) (S.rgba p 1)
      visible = L.pcf3x3 caster (1/shadowResolution) 0.00026 lightSpace
      cast = 0.24 + 0.76*visible
      lit = L.coatedShade hit finish puddle 0.37
          [ S.Ambient (S.v3 0.51 0.73 1.5)
          , L.shadow cast reflectedLight
          , S.PointLight (S.v3 2.06 2.06 (-2.32)) (S.v3 3.5 1.9 0.8) 0.35
          ]
      reflectionUV = (uv slots)+S.v2 (nx*0.51) (nz*1.06)
      mirror = S.xyz (SampleAt reflections reflectionUV)
      f = S.fresnel 0.21 (S.dot (S.unit ((eye slots)-p)) normal)
      seam = 0.58 + 0.42*grout
      shade = S.scale (seam*(0.85+0.21*grain)) (sqrt (S.maxE 0 lit))
      shadow x0 z0 =
        let delta = (p-S.v3 x0 0 z0)*S.v3 3.4 1 5.8
        in 1-0.8*exp (negate (S.dot delta delta))
      contact = shadow (-0.53) 0.24 * shadow 0.53 (-0.24)
      skipping = S.scale (0.39*S.norm drops) (S.mix (S.v3 0.42 0.63 0.79) (S.v3 1 0.73 0.38) (light slots))
      silvery = S.scale (puddle*(0.22+0.94*f)*seam) mirror
      transmission = 1-(1-visible)*(0.26+0.21*light slots)
      floorColour = skipping + S.scale transmission (shade + silvery)
      far = 0.58 * S.smoothstep 6 23 x
  in S.rgba (S.mix (S.scale contact floorColour) (S.v3 0.06 0.23 0.34) far) 1

silvering :: Slots -> TextureSlot -> FragmentShader
silvering slots acrossPane = FragmentShader $
  let p = InterpolatedPosition
      d = S.unit ((eye slots)-p)
      cosine = abs (S.dot d (S.unit (S.v3 1 0 (FloatLiteral (-glassSlope)))))
      q = S.v2 (S.z p) (S.y p)
      grain = S.noise2 (q*S.v2 57 3) - 0.5
      flecks = S.noise2 (q*S.v2 380 232)
      edge = S.x q - FloatLiteral glassEnd
      bevel = exp (-130*abs (edge-0.03)) + 0.28*exp (-220*abs (edge-0.083))
      distance = S.norm (q-S.v2 0 1.4)
      memory = S.smoothstep 9.4 11.3 (clock slots) * (1-S.smoothstep 12.3 13.5 (clock slots))
      flare = memory * exp (-11*distance)
      bend = S.v2 (0.0023*(wet slots)*grain) (0.004*(wet slots)*(flecks-0.5))
      pos = S.clamp 0.001 0.999 ((uv slots)+bend)
      sampleAt k = S.xyz (SampleAt acrossPane (pos+S.v2 0 k))
      reflected = (sampleAt (-0.002)+sampleAt 0+sampleAt 0.002)/3
      sheen = S.v3 0.13 0.34 0.53 + S.scale (moonTime slots) (S.v3 0.065 0.12 0.14)
      tinting = S.scale (0.18+0.09*grain+bevel+2.5*flare) sheen
      luminous = S.scale (0.79-0.4*(light slots)) reflected + tinting
      opacity = S.fresnel 0.072 cosine + 0.12*bevel + 0.23*flare
  in S.rgba luminous (S.clamp 0 0.43 opacity)

-- Circle of confusion in screen-height units, from reciprocal camera
-- depth. In focus, resolve four sensor samples. Behind the subjects,
-- use a sixteen-point aperture and reject nearer samples.
focus :: Slots -> UniformSlot -> TextureSlot -> TextureSlot -> TextureSlot -> FragmentShader
focus slots gridSize colourMap depthMap mistMap = FragmentShader $
  let p = InterpolatedUV
      texel = S.v2 (1/S.w (Uniform (acrossFilm slots))) (1/S.w (Uniform (upFilm slots)))
      output = S.xy (Uniform gridSize)
      pixel = (output-texel)*0.5
      sampleAt point = S.xyz (SampleAt colourMap point)
      depthAt point = reciprocalDepth nearClip farClip (S.x (SampleAt depthMap point))
      focusDistance = 1/S.z (eye slots)
      difference = focusDistance - depthAt p
      blur = S.maxE 0 (difference-0.078)
      near x y = sampleAt (p+pixel*S.v2 x y)
      raw = 0.25*(near (-1) (-1) + near (-1) 1 + near 1 (-1) + near 1 1)
      -- The moving ink is carried in alpha. Include the perspective
      -- change across the frame, especially at the near end of a carriage.
      motion = 0.5*(1-S.saturate (S.w (SampleAt colourMap p)))
      aperture = S.v2 (S.norm (S.xyz (Uniform (acrossFilm slots)))) (S.norm (S.xyz (Uniform (upFilm slots))))
      dir = S.dot (S.xyz (Uniform (lensAxis slots))) (rail slots)
      dx = S.dot (S.unit (S.xyz (Uniform (acrossFilm slots)))) (rail slots)
      dy = S.dot (S.unit (S.xyz (Uniform (upFilm slots)))) (rail slots)
      speed = S.v2 dx (-dy) / aperture - S.scale dir (2*p-1)
      trail i =
        let alongShutter = S.scale (motion*depthAt p*0.009*FloatLiteral i) speed
            weight = FloatLiteral (8-abs i)
            hit = S.clamp texel (1-texel) (p + alongShutter)
        in S.scale weight (sampleAt hit)
      streak = sum (map trail [-7..7])/64
      sharp = S.branch (Compare Greater motion 0.01) (0.13*raw+0.87*streak) raw
      radius = S.scale (0.032*blur) (output / S.splat (S.y output))
      tap i =
        let f = fromIntegral i :: Float
            r = FloatLiteral (sqrt ((f+0.5)/16))
            a = f*2.4
            direction = S.v2 (FloatLiteral (sin a)) (FloatLiteral (cos a))
            at = S.clamp texel (1-texel) (p + radius*S.scale r direction)
            rgb = sampleAt at
            energy = S.dot rgb rgb
            weight = S.smoothstep 0.04 0.112 (focusDistance-depthAt at)
                   * (1+0.49*S.minE 2 energy)
        in S.scale weight (S.rgba rgb 1)
      taps = sum (map tap [0::Int ..15])
      soft = (sharp + S.xyz taps) / S.splat (1+S.w taps)
      inFocus = S.mix sharp (S.branch (Compare Greater blur 0.003) soft sharp)
                           (S.smoothstep 0.003 0.067 blur)
      mist = S.xyz (SampleAt mistMap p)
      negative = sqrt (inFocus*inFocus + mist)
  in S.rgba negative 1

bloom :: Slots -> TextureSlot -> FragmentShader
bloom slots sharpMap = FragmentShader $
  let px = S.v2 (1/S.w (Uniform (acrossFilm slots))) (1/S.w (Uniform (upFilm slots)))
      tap x y = S.xyz (SampleAt sharpMap (InterpolatedUV + px*S.v2 x y))
      colourSum = tap (-1) (-1)+tap 1 (-1)+tap (-1) 1+tap 1 1
  in S.rgba (S.clamp 0 6 (0.25*colourSum - 0.43)) 1

diffuse :: Slots -> TextureSlot -> FragmentShader
diffuse slots glowMap = FragmentShader $
  let px = S.v2 (4/S.w (Uniform (acrossFilm slots))) (4/S.w (Uniform (upFilm slots)))
      tap i j = S.xyz (SampleAt glowMap (S.clamp px (1-px) (InterpolatedUV + px*S.v2 i j)))
      disk = sum [tap (FloatLiteral i) (FloatLiteral j) | i <- [-2..2], j <- [-2..2]]
  in S.rgba (disk/25) 1

printScene :: Slots -> TextureSlot -> TextureSlot -> TextureSlot -> FragmentShader
printScene slots negative highlights wideGlow = FragmentShader $
  let p = InterpolatedUV
      px = S.v2 (1/S.w (Uniform (acrossFilm slots))) (1/S.w (Uniform (upFilm slots)))
      film = S.xyz (SampleAt negative p)
      tap x y = S.xyz (SampleAt highlights (p+px*S.v2 x y))
      crossAt k = 0.25*(tap k 0 + tap (-k) 0 + tap 0 k + tap 0 (-k))
      corner k = 0.25*(tap k k + tap k (-k) + tap (-k) k + tap (-k) (-k))
      halation i j =
        let address = S.clamp 0.01 0.99 (p + px*S.v2 i j)
        in S.xyz (SampleAt wideGlow address)
      halo = sum [halation (FloatLiteral i) (FloatLiteral j) | i <- [-16,0,16], j <- [-16,0,16]]/9
      glow = 0.29*crossAt 3+0.19*corner 4+0.18*crossAt 8+0.21*halation 0 0+0.55*halo
      d = p - 0.5
      vignette = 1.04 - 0.73*S.dot d d
      colourCurve = S.maxE 0 (film*1.071 - S.v3 0.023 0.032 0.039)
  in S.rgba (S.scale vignette (colourCurve + glow)) 1
