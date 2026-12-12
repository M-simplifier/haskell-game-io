-- | Assign texture and uniform slots once, then supply a Haskell input
-- record each time a material is drawn.
module GameIO.Graphics.Program
  ( Bindings, sampler, parameter, parameterMat4, mapInputs
  , BindingError(..), Mat4Slot, uniformMat4, compileBindings
  , Program, withProgram, programMaterial, bind, programDraw, programField
  ) where

import Control.Exception (Exception, bracket, throwIO)
import Data.Word (Word32)
import GameIO.Graphics
import GameIO.Graphics.Shader

data BindingError = TooManySamplers | TooManyParameters deriving (Eq, Show)
instance Exception BindingError

data Slots = Slots [TextureSlot] !Word32

-- Each vector or matrix has one projection. A matrix writes its four columns
-- together, so drawing it needs only one projection from the input record.
data Projections p = Projections [(TextureSlot, p -> Texture)] [p -> [Vec4]]

newtype Bindings p a = Bindings (Slots -> Either BindingError (a, Slots, Projections p))

instance Functor (Bindings p) where
  fmap f (Bindings build) = Bindings $ \slots -> do
    (x, next, fields) <- build slots
    pure (f x, next, fields)

instance Applicative (Bindings p) where
  pure x = Bindings $ \slots -> Right (x, slots, Projections [] [])
  Bindings fun <*> Bindings arg = Bindings $ \slots -> do
    (f, afterFun, Projections textures uniforms) <- fun slots
    (x, afterArg, Projections moreTextures moreUniforms) <- arg afterFun
    pure (f x, afterArg, Projections (textures ++ moreTextures) (uniforms ++ moreUniforms))

-- | Declare one texture. The returned slot is available to both stages.
sampler :: (p -> Texture) -> Bindings p TextureSlot
sampler get = Bindings $ \(Slots remaining index) -> case remaining of
  [] -> Left TooManySamplers
  slot : rest -> pure (slot, Slots rest index, Projections [(slot, get)] [])

-- | Declare one vector uniform. Read it with 'Uniform' in either stage.
parameter :: (p -> Vec4) -> Bindings p UniformSlot
parameter get = declareUniforms 1 uniformSlot (\p -> [get p])

-- | Four consecutive vector slots in column order, assigned as a unit.
data Mat4Slot = Mat4Slot !UniformSlot !UniformSlot !UniformSlot !UniformSlot

-- | Declare a matrix uniform. It consumes four vector slots.
parameterMat4 :: (p -> Mat4) -> Bindings p Mat4Slot
parameterMat4 get = declareUniforms 4 at (mat4Columns . get)
  where
    at i = Mat4Slot <$> uniformSlot i <*> uniformSlot (i + 1)
                    <*> uniformSlot (i + 2) <*> uniformSlot (i + 3)

-- | Read the bound matrix in either shader stage.
uniformMat4 :: Mat4Slot -> Expr local stage Mat4
uniformMat4 (Mat4Slot x y z w) = MakeMat4 (Uniform x) (Uniform y) (Uniform z) (Uniform w)

declareUniforms :: Word32 -> (Word32 -> Maybe a) -> (p -> [Vec4]) -> Bindings p a
declareUniforms count locations get = Bindings $ \(Slots remaining index) ->
  case locations index of
    Nothing -> Left TooManyParameters
    Just slots -> pure (slots, Slots remaining (index + count), Projections [] [get])

-- | Reuse a declaration over a field of a larger input record.
mapInputs :: (q -> p) -> Bindings p a -> Bindings q a
mapInputs project (Bindings build) = Bindings $ \slots -> do
  (x, next, Projections textures uniforms) <- build slots
  pure (x, next, Projections [(slot, get . project) | (slot, get) <- textures]
                            (map (. project) uniforms))

-- | Resolve a layout without a renderer. Slot exhaustion is reported before
-- any input records are projected. Apply the resulting function at draw time.
compileBindings :: Bindings p a -> Either BindingError (a, p -> ShaderInputs)
compileBindings (Bindings build) = do
  (result, _, Projections textures uniforms) <- build (Slots [minBound .. maxBound] 0)
  -- Screen historically visits texture dependencies in reverse slot order.
  let reverseTextures = reverse textures
      inputs p = ShaderInputs [(slot, get p) | (slot, get) <- reverseTextures]
                              (concatMap ($ p) uniforms)
  pure (result, inputs)

data Program p = Program !Material (p -> ShaderInputs)

-- | Assign slots before creating the material. Use the returned program
-- inside the callback, where its material is alive.
withProgram :: Renderer -> PipelineMode -> Bindings p (VertexShader, FragmentShader)
            -> (Program p -> IO a) -> IO a
withProgram renderer mode declarations use = do
  ((vertex, fragment), inputs) <- either throwIO pure (compileBindings declarations)
  bracket (createMaterial renderer (MaterialConfig mode vertex fragment)) (destroyMaterial renderer)
    (\material -> use (Program material inputs))

-- | Use the material with a draw constructor and inputs produced by 'bind'.
programMaterial :: Program p -> Material
programMaterial (Program material _) = material

-- | Project the textures and uniforms for one draw.
bind :: Program p -> p -> ShaderInputs
bind (Program _ inputs) = inputs

-- | Draw an indexed mesh using the program and its input record.
programDraw :: Program p -> Mesh -> Mat4 -> p -> WorldDraw
programDraw program mesh matrix p =
  WorldDrawWith mesh (programMaterial program) (bind program p) matrix

-- | Draw a field of copies of an indexed mesh with one input record.
programField :: Program p -> Mesh -> InstanceCount -> Mat4 -> p -> WorldDraw
programField program mesh count matrix p =
  WorldField mesh count (programMaterial program) (bind program p) matrix
