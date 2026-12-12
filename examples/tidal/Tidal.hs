-- | A sea and a clockwork sky photographed at the same instant. Only
-- the viewpoint decides which of the two is behind the cut.
module Tidal
  ( Gallery, Pass (..), withGallery, picture, wingTips
  , Sampling (..), renderSize, pictureWith
  ) where

import Control.Monad.Trans.Cont (runContT)
import Flight (Shot)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Shader (defaultVertexShader)
import Tidal.Core
import Tidal.Ocean
import Tidal.Optics
import qualified Tidal.Orrery as O
import Tidal.Pilot
import qualified Tidal.Whale as W

data Pass = ReflectedOrrery | Reflection | Strait | Orrery | Crossing | Bloom deriving (Eq, Ord, Show)

data Sampling = Native | Fine deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- Keep supersampling within five megapixels. For larger outputs the
-- requested canvas is preserved at native resolution.
renderSize :: Sampling -> (Int,Int) -> (Int,Int)
renderSize Native size = size
renderSize Fine size@(w,h)
  | w <= 0 || h <= 0 || max w h > 4096 = size
  | w*h <= 1280*720 = (2*w,2*h)
  | w*h <= 1920*1080 = ((3*w+1) `div` 2,(3*h+1) `div` 2)
  | otherwise = size

data Gallery = Gallery Optics Pilot W.Pod O.Clock Mesh Material Material

withGallery :: Renderer -> (Gallery -> IO a) -> IO a
withGallery r = runContT $ Gallery
  <$> grind r <*> dress r <*> W.raise r <*> O.wind r
  <*> upload r [swell]
  <*> paint r WorldDepth seaVertex seaFragment
  <*> paint r OverlayReplace defaultVertexShader sky
  where
    swell = grid 280 280 $ \u v -> Vertex (spanAt u) (-10) (spanAt v) u v white
    spanAt a = let b = 2*a-1 in b*(28+370*b*b)

picture :: Gallery -> (Int,Int) -> Shot -> Picture Pass
picture = pictureWith Fine

pictureWith :: Sampling -> Gallery -> (Int,Int) -> Shot -> Picture Pass
pictureWith quality (Gallery optics character pod clockwork ocean water dawn) size shot =
  Picture
    [ Layer ReflectedOrrery RGBA16Float (scaled 2) (pure (O.revolve clockwork reflected shot))
    , Layer Reflection RGBA16Float (scaled 2) (reflection <$> colorOf ReflectedOrrery)
    , Layer Strait RGBA16Float (scaled 1) (tide <$> colorOf Reflection)
    , Layer Orrery RGBA16Float (scaled 1) (pure (O.revolve clockwork view shot))
    , Layer Crossing RGBA16Float (scaled 1) (compose optics view (flight character view shot) foreground
        <$> colorOf Strait <*> depthOf Strait <*> colorOf Orrery <*> depthOf Orrery)
    , Layer Bloom RGBA16Float (scaled 4) (glare optics view <$> colorOf Crossing)
    ] (expose optics view size <$> colorOf Crossing <*> colorOf Bloom)
  where
    scaled n = let up i = (i+n-1) `div` n in Fixed (up w) (up h)
    (w,h) = renderSize quality size
    view = viewAt (w,h) shot
    reflected = mirror view
    strait v surfaces = FrameWithBackground (Color 0 0 0 1)
      [OverlayBatchWith Nothing dawn (inputs v [] []) (screen (film v))]
      (W.rocks pod v : surfaces) []
    reflection other = strait reflected (glass optics reflected other ++ W.sail pod reflected shot)
    -- Keep transparent draws on the side where their light originates.
    -- A near-side fin overlays the view through the opening. From behind,
    -- that same fin belongs to the image visible only through the opening.
    shoal = W.sail pod view shot
    tide image = strait view
      (WorldDrawWith ocean water (inputs view [image] []) (matrix view)
        : if fromSea view then [] else shoal)
    foreground = (if fromSea view then shoal else []) ++ [O.passage clockwork view shot]
