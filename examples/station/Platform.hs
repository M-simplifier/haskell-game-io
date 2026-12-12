-- | Last Platform. One timeline drives the direct and mirrored photographs.
module Platform (Platform, Pass(..), withPlatform, picture) where

import Actor qualified
import Control.Monad.Trans.Cont (ContT(..))
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Screen qualified as G
import GameIO.Graphics.Shader (FragmentShader, TextureSlot, defaultVertexShader)
import Lens qualified
import Platform.Lights
import Platform.Stage
import Platform.Station qualified as S
import Platform.Train qualified as T
import Platform.Weather qualified as W

data Pass = Pavement | Beyond | Umbra | Terminal | Air | Focus | Bloom | Halo | Negative | Pane
  deriving (Eq,Ord,Show)

type Image = (View,Texture)
data Ground = Ground View Mat4 Texture Texture
data Plate = Plate View Vec4 Texture Texture Texture
data Print = Print View Texture Texture Texture

data Platform = Platform
  { hall :: S.Station
  , train :: T.Express
  , rain :: W.Rain
  , cast :: Actor.Actor
  , lens :: Lens.Lens
  , tiles :: Mesh
  , pane :: Mesh
  , metal :: Enamel
  , flooring :: P.Program Ground
  , silver :: P.Program Image
  , sky :: G.Screen View
  , air :: G.Screen Image
  , iris :: G.Screen Plate
  , glare :: G.Screen Image
  , halo :: G.Screen Image
  , grade :: G.Screen Print
  }

image :: (Slots -> TextureSlot -> FragmentShader) -> P.Bindings Image FragmentShader
image f = f <$> P.mapInputs fst filmBindings <*> P.sampler snd

withPlatform :: Renderer -> (Platform -> IO a) -> IO a
withPlatform r = runContT $ Platform
  <$> S.build r <*> T.assemble r <*> W.seed r
  <*> ContT (Actor.withActor r) <*> ContT (Lens.withLens r)
  <*> upload r S.platform <*> upload r S.glass
  <*> coat r enamel
  <*> surface WorldDepth pavement
  <*> surface WorldAlpha (image silvering)
  <*> ContT (G.withScreen r (vault <$> filmBindings))
  <*> effect W.vapour
  <*> ContT (G.withScreen r plate)
  <*> effect bloom
  <*> effect diffuse
  <*> ContT (G.withScreen r paper)
  where
    surface mode declarations = ContT (P.withProgram r mode ((defaultVertexShader,) <$> declarations))
    pavement = stone <$> P.mapInputs (\(Ground v _ _ _) -> v) filmBindings
                     <*> P.parameterMat4 (\(Ground _ m _ _) -> m)
                     <*> P.sampler (\(Ground _ _ c _) -> c)
                     <*> P.sampler (\(Ground _ _ _ d) -> d)
    effect f = ContT (G.withScreen r (image f))
    plate = focus <$> P.mapInputs (\(Plate v _ _ _ _) -> v) filmBindings
                  <*> P.parameter (\(Plate _ pixels _ _ _) -> pixels)
                  <*> P.sampler (\(Plate _ _ c _ _) -> c)
                  <*> P.sampler (\(Plate _ _ _ d _) -> d)
                  <*> P.sampler (\(Plate _ _ _ _ m) -> m)
    paper = printScene <$> P.mapInputs (\(Print v _ _ _) -> v) filmBindings
                       <*> P.sampler (\(Print _ c _ _) -> c)
                       <*> P.sampler (\(Print _ _ g _) -> g)
                       <*> P.sampler (\(Print _ _ _ h) -> h)

picture :: Platform -> (Int,Int) -> Float -> Float -> Float -> Picture Pass
picture scene size@(w,h) t offset wetAmount =
  Picture
    [ Layer Pavement RGBA16Float (Fixed ((rx+1) `div` 2) ((ry+1) `div` 2)) (pure (render (reflection v) [] []))
    , Layer Beyond RGBA16Float (Fixed ((rx+1) `div` 2) ((ry+1) `div` 2)) (pure beyond)
    , Layer Umbra RGBA8 (Fixed shadowResolution shadowResolution) (pure shadow)
    , Layer Terminal RGBA16Float (Fixed rx ry) (street <$> colorOf Pavement <*> colorOf Beyond <*> depthOf Umbra)
    , Layer Air RGBA16Float (Divide 2) (filterImage 2 (air scene) <$> depthOf Terminal)
    , Layer Focus RGBA16Float Full (developImage <$> colorOf Terminal <*> depthOf Terminal <*> colorOf Air)
    , Layer Bloom RGBA16Float (Divide 4) (filterImage 4 (glare scene) <$> colorOf Focus)
    , Layer Halo RGBA16Float (Divide 12) (filterImage 12 (halo scene) <$> colorOf Bloom)
    , Layer Negative RGBA16Float Full (printImage <$> colorOf Focus <*> colorOf Bloom <*> colorOf Halo)
    , Layer Pane RGBA16Float Full (pure (Lens.beads (lens scene) size t offset wetAmount))
    ] (Lens.develop (lens scene) size t offset wetAmount <$> colorOf Negative <*> colorOf Pane)
  where
    enlarged i
      | max w h <= 4096 && w*h <= 1280*720 = 2*i
      | max w h <= 4096 && w*h <= 1920*1080 = (3*i+1) `div` 2
      | otherwise = i
    (rx,ry) = (enlarged w,enlarged h)
    -- The lens and scene use the same aspect, even at an odd resolution.
    final = camera size t offset wetAmount
    v = final {extent=(rx,ry)}
    black = Color 0 0 0 1
    backing view = G.screenBatch (sky scene) (extent view) view
    render view front back = FrameWithBackground black [backing view]
      (front ++ S.station (hall scene) view (metal scene) ++ T.pass (train scene) view (metal scene) ++
       Actor.actors (cast scene) (matrix view) (origin view) t (pulse view) wetAmount ++ back) []
    other = lookingGlass v
    beyond = FrameWithBackground black [backing other]
      (S.riverbank (hall scene) other (metal scene) : T.pass (train scene) other (metal scene)) []
    (sourcePosition,lightProjection) = shadowCamera v
    shadow = Frame black (Actor.actors (cast scene) lightProjection sourcePosition t (pulse v) wetAmount) []
    street mirror ghost depth = render v
      [P.programDraw (flooring scene) (tiles scene) (matrix v) (Ground v lightProjection mirror depth)]
      (W.shower (rain scene) v ++ [P.programDraw (silver scene) (pane scene) (matrix v) (v,ghost)])
    developImage source depth mist = G.screen (iris scene) size (Plate v sampleGrid source depth mist)
    sampleGrid = Vec4 (1/fromIntegral w) (1/fromIntegral h) 0 0
    filterImage k m texture = G.screen m (upTo w,upTo h) (final,texture)
      where upTo i = (i+k-1) `div` k
    printImage colourImage glow radius = G.screen (grade scene) size (Print final colourImage glow radius)
