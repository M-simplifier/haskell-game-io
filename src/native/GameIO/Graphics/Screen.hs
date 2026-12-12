-- | Bind a Haskell record to a screen-space material. The same applicative
-- expression assigns slots to the shader and projects their values at draw
-- time. This is a convenience for filters, procedural backgrounds and the
-- final display pass. Use a world pipeline for depth writes.
module GameIO.Graphics.Screen
  ( Bindings, sampler, parameter, BindingError(..), Screen, withScreen
  , screen, screenBatch
  ) where

import Control.Exception (Exception, bracket, throwIO)
import Data.Word (Word32)
import GameIO.Graphics
import GameIO.Graphics.Shader

-- The frame does not reevaluate the layout computation. It only runs the
-- projections retained in the two lists.
data Layout p = Layout [TextureSlot] !Word32
  [(TextureSlot, p -> Texture)] [p -> Vec4]

data BindingError = TooManySamplers | TooManyParameters deriving (Eq, Show)
instance Exception BindingError

newtype Bindings p a = Bindings (Layout p -> Either BindingError (a, Layout p))

instance Functor (Bindings p) where
  fmap f (Bindings build) = Bindings $ \l -> do
    (x, next) <- build l
    pure (f x, next)

instance Applicative (Bindings p) where
  pure x = Bindings $ \l -> Right (x,l)
  Bindings fun <*> Bindings arg = Bindings $ \l -> do
    (f, afterFun) <- fun l
    (a, afterArg) <- arg afterFun
    pure (f a, afterArg)

-- | Declare one texture. The shader may sample this slot many times.
sampler :: (p -> Texture) -> Bindings p TextureSlot
sampler get = Bindings $ \(Layout remaining i images values) -> case remaining of
  [] -> Left TooManySamplers
  slot:rest -> pure (slot, Layout rest i ((slot,get):images) values)

-- | Declare one vector uniform. Use 'Uniform' to read it in the shader.
parameter :: (p -> Vec4) -> Bindings p UniformSlot
parameter get = Bindings $ \(Layout remaining i images values) ->
  case uniformSlot i of
    Nothing -> Left TooManyParameters
    Just slot -> pure (slot, Layout remaining (i+1) images (get:values))

data Screen p = Screen !Material (p -> ShaderInputs)

-- | Allocate once. Slot exhaustion is checked before creating the material.
-- The supplied shader should use the slots returned by the bindings.
withScreen :: Renderer -> Bindings p FragmentShader -> (Screen p -> IO a) -> IO a
withScreen renderer (Bindings build) use =
  case build (Layout [minBound .. maxBound] 0 [] []) of
    Left issue -> throwIO issue
    Right (fragment, Layout _ _ images revValues) ->
      let config = MaterialConfig OverlayReplace defaultVertexShader fragment
          values = reverse revValues
          bind p = ShaderInputs [(slot, get p) | (slot,get) <- images] (map ($ p) values)
      in bracket (createMaterial renderer config) (destroyMaterial renderer)
           (\material -> use (Screen material bind))

-- | Cover an entire target in one triangle, UV (0,0) at top left.
screenBatch :: Screen p -> (Int,Int) -> p -> OverlayBatch
screenBatch (Screen material bind) (width,height) p =
  OverlayBatchWith Nothing material (bind p) [corner 0 0, corner 2 0, corner 0 2]
  where
    corner u v = Vertex (u * fromIntegral width) (v * fromIntegral height) 0 u v (Color 1 1 1 1)

screen :: Screen p -> (Int,Int) -> p -> Frame
screen effect size p = Frame (Color 0 0 0 0) [] [screenBatch effect size p]
