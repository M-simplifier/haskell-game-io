-- | Bind a Haskell record to a screen-space material. The same applicative
-- expression assigns slots to the shader and projects their values at draw
-- time. This is a convenience for filters, procedural backgrounds and the
-- final display pass. Use a world pipeline for depth writes.
module GameIO.Graphics.Screen
  ( Bindings, sampler, parameter, BindingError(..), Screen, withScreen
  , screen, screenBatch
  ) where

import GameIO.Graphics
import GameIO.Graphics.Program
import GameIO.Graphics.Shader (FragmentShader, defaultVertexShader)

newtype Screen p = Screen (Program p)

-- | Allocate once. Slot exhaustion is checked before creating the material.
-- The supplied shader should use the slots returned by the bindings.
withScreen :: Renderer -> Bindings p FragmentShader -> (Screen p -> IO a) -> IO a
withScreen renderer fragment use =
  withProgram renderer OverlayReplace ((,) defaultVertexShader <$> fragment) (use . Screen)

-- | Cover an entire target in one triangle, UV (0,0) at top left.
screenBatch :: Screen p -> (Int,Int) -> p -> OverlayBatch
screenBatch (Screen program) (width,height) p =
  OverlayBatchWith Nothing (programMaterial program) (bind program p) [corner 0 0, corner 2 0, corner 0 2]
  where
    corner u v = Vertex (u * fromIntegral width) (v * fromIntegral height) 0 u v (Color 1 1 1 1)

screen :: Screen p -> (Int,Int) -> p -> Frame
screen effect size p = Frame (Color 0 0 0 0) [] [screenBatch effect size p]
