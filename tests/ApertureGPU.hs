module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word32LE)
import Data.ByteString.Lazy qualified as BL
import Data.Word (Word8)
import GameIO.Graphics
import GameIO.Graphics.Aperture
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Image (encodePng, rgbaImage)
import System.Environment (getArgs)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [] -> run Nothing
    ["--capture", prefix] -> run (Just prefix)
    ["--emit-spirv", path] -> BL.writeFile path
      (toLazyByteString (foldMap word32LE (compileFragmentShader opening)))
    _ -> fail "Usage: aperture-gpu [--capture PATH_PREFIX | --emit-spirv PATH]"

run :: Maybe FilePath -> IO ()
run capture = withOffscreenRenderer $ \renderer -> do
  putStrLn ("Adapter " ++ rendererAdapterName renderer)
  withTarget renderer $ \amberTarget -> withTarget renderer $ \indigoTarget ->
    withTarget renderer $ \compositeTarget -> withTarget renderer $ \probeTarget ->
      withMaterial renderer WorldDepthLessOrEqual opening $ \compositeMaterial ->
        withMaterial renderer WorldDepthLessOrEqual depthProbe $ \probeMaterial ->
          withMesh renderer screen $ \screenMesh ->
            withScene renderer amber $ \amberScene -> withScene renderer indigo $ \indigoScene ->
              forM_ trials $ \(Trial label current controls@(Vec4 _ forward radius far) distance) -> do
                projection <- convert (perspectiveMat4 (pi/2) aspect near far)
                let (currentTarget, otherTarget, currentScene, otherScene) = case current of
                      Amber -> (amberTarget, indigoTarget, amber, indigo)
                      Indigo -> (indigoTarget, amberTarget, indigo, amber)
                    worldPasses = [ RenderPass amberTarget (amberScene projection)
                                  , RenderPass indigoTarget (indigoScene projection) ]
                    compositeTextures = [ renderTargetTexture currentTarget, renderTargetDepth currentTarget
                                        , renderTargetTexture otherTarget, renderTargetDepth otherTarget ]
                    composite = fullScreen screenMesh compositeMaterial compositeTextures [controls]
                    probe = fullScreen screenMesh probeMaterial [renderTargetDepth compositeTarget] []
                color <- renderOffscreenReadback renderer
                  (worldPasses ++ [RenderPass compositeTarget composite]) compositeTarget
                depth <- renderOffscreenReadback renderer [RenderPass probeTarget probe] probeTarget
                verify label (realToFrac forward) (realToFrac radius) (realToFrac far)
                  distance currentScene otherScene color depth
                forM_ capture $ \prefix -> do
                  savePng (prefix ++ "-" ++ label ++ "-color.png") color
                  savePng (prefix ++ "-" ++ label ++ "-depth.png") depth
                putStrLn (label ++ " matches color and depth in all " ++ show (width * height) ++ " pixels")

width, height :: Int
width = 96
height = 64

near, aspect :: Float
near = 0.25
aspect = fromIntegral width / fromIntegral height

data Side = Amber | Indigo
data Trial = Trial !String !Side !Vec4 !(Maybe Double)

-- Uniform zero holds the eye Z coordinate, forward sign, opening radius, and
-- far distance. The final field is the independently assigned geometric hit.
trials :: [Trial]
trials =
  [ Trial "toward-indigo" Amber (Vec4 3 (-1) 2 32) (Just 3)
  , Trial "toward-amber" Indigo (Vec4 (-3) 1 2 32) (Just 3)
  , Trial "near-clipped-indigo" Amber (Vec4 1e-7 (-1) 2 32) (Just 1e-7)
  , Trial "near-clipped-amber" Indigo (Vec4 (-1e-7) 1 2 32) (Just 1e-7)
  , Trial "facing-away" Amber (Vec4 3 1 2 32) Nothing
  , Trial "parallel" Amber (Vec4 3 0 2 32) Nothing
  , Trial "on-plane" Indigo (Vec4 0 (-1) 2 32) Nothing
  , Trial "at-far" Amber (Vec4 32 (-1) 32 32) Nothing
  , Trial "beyond-far" Amber (Vec4 34 (-1) 32 32) Nothing
  , Trial "near-far-rounding" Amber (Vec4 5e8 (-1) 5e8 1e9) (Just 5e8)
  ]

opening :: FragmentShader
opening = depthComposite planeDepth interior tint
  where
    controls = S.uniform 0
    eye = S.v3 0 0 (S.x controls)
    ray = S.v3 ((-S.y controls) * FloatLiteral aspect * (2 * S.x InterpolatedUV - 1))
      (1 - 2 * S.y InterpolatedUV) (S.y controls)
    intersection = portalIntersection eye ray (S.v4 0 0 1 0)
    planeDepth = perspectiveDepth (FloatLiteral near) (S.w controls) intersection
    interior = letExpr (S.scale (intersection / S.z controls) ray) $ \hit ->
      letExpr (S.x hit - 0.17) $ \across -> letExpr (S.y hit + 0.12) $ \up ->
        1 - across * across - 2 * up * up
    tint color = S.v4 (S.y color) (S.z color) (S.x color) (S.w color)

depthProbe :: FragmentShader
depthProbe = FragmentShader $
  letExpr (S.x (SampleAt Texture0 InterpolatedUV)) $ \depth ->
    letExpr (depth * 255) $ \scaled -> letExpr (S.floorE scaled) $ \coarse ->
      S.v4 (coarse / 255) (scaled - coarse) (S.choose (Compare EqualF depth 1) 1 0) 1

withMaterial :: Renderer -> PipelineMode -> FragmentShader -> (Material -> IO a) -> IO a
withMaterial renderer mode fragment =
  bracket (createMaterial renderer (MaterialConfig mode defaultVertexShader fragment)) (destroyMaterial renderer)

withTarget :: Renderer -> (RenderTarget -> IO a) -> IO a
withTarget renderer = bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer)

withMesh :: Renderer -> Either PlanError MeshData -> (Mesh -> IO a) -> IO a
withMesh renderer description = bracket (convert description >>= createMesh renderer) (destroyMesh renderer)

fullScreen :: Mesh -> Material -> [Texture] -> [Vec4] -> Frame
fullScreen mesh material textures parameters = Frame (Color 0 0 0 1)
  [WorldDrawWith mesh material (ShaderInputs (zip [Texture0 .. Texture3] textures) parameters) identityMat4] []

screen :: Either PlanError MeshData
screen = quad $ \u v -> Vertex (2*u - 1) (2*v - 1) 0 u v (Color 1 1 1 1)

data Rectangle = Rectangle !Int !Int !Int !Int !Float !Color
data Scene = Scene !Color ![Rectangle]

amber, indigo :: Scene
amber = Scene (rgb 215 136 39)
  [ Rectangle 17 24 42 40 1 (rgb 218 66 41)
  , Rectangle 55  7 81 46 8 (rgb 194 111 51)
  , Rectangle 79 27 89 54 4 (rgb 249 193 106)
  ]
indigo = Scene (rgb 76 124 220)
  [ Rectangle 45 10 54 40 1.25 (rgb 59 182 161)
  , Rectangle 28 32 66 53 9 (rgb 99 57 171)
  ]

rgb :: Float -> Float -> Float -> Color
rgb red green blue = Color (red/255) (green/255) (blue/255) 1

withScene :: Renderer -> Scene -> ((Mat4 -> Frame) -> IO a) -> IO a
withScene renderer (Scene background rectangles) use = meshes rectangles []
  where
    meshes [] resident = use $ \projection ->
      Frame background [WorldDraw mesh Nothing projection | mesh <- reverse resident] []
    meshes (rect : rest) resident = withMesh renderer (geometry rect) $ \mesh ->
      meshes rest (mesh : resident)

geometry :: Rectangle -> Either PlanError MeshData
geometry (Rectangle left top right bottom distance color) = quad $ \u v ->
  let x = (fromIntegral left + u * fromIntegral (right - left)) / fromIntegral width
      y = (fromIntegral top + v * fromIntegral (bottom - top)) / fromIntegral height
  in Vertex ((2*x - 1) * aspect * distance) ((1 - 2*y) * distance) (-distance) u v color

quad :: (Float -> Float -> Vertex) -> Either PlanError MeshData
quad corner = meshData [corner 0 0, corner 1 0, corner 1 1, corner 0 1] [0, 1, 2, 0, 2, 3]

verify :: String -> Double -> Double -> Double -> Maybe Double -> Scene -> Scene
       -> FramePixels -> FramePixels -> IO ()
verify label forward radius far distance current other colorPixels depthPixels = do
  forM_ [colorPixels, depthPixels] $ \pixels ->
    unless (pixelWidth pixels == width && pixelHeight pixels == height
         && BS.length (pixelRGBA8 pixels) == 4 * width * height) (fail "Aperture readback extent mismatch")
  forM_ [(x,y) | y <- [0..height - 1], x <- [0..width - 1]] $ \position@(x,y) -> do
    let (currentColor, currentDistance) = sceneAt current position
        (otherColor, otherDistance) = sceneAt other position
        -- Analytic coverage at the pixel center in Double. Visibility uses
        -- view distances, independently of the device-depth shader decisions.
        visible hit =
          let u = (fromIntegral x + 0.5) / fromIntegral width
              v = (fromIntegral y + 0.5) / fromIntegral height
              across = -forward * realToFrac aspect * (2*u - 1) * hit / radius - 0.17
              up = (1 - 2*v) * hit / radius + 0.12
          in across * across + 2 * up * up < 1
            && all (maybe True (>= hit)) [currentDistance, otherDistance]
        isOther = maybe False visible distance
        (expectedColor, expectedDistance) = if isOther then (tint otherColor, otherDistance)
                                                      else (currentColor, currentDistance)
        expectedDepth = maybe 1 project expectedDistance
        actualColor = pixelAt colorPixels position
        actualDepth = pixelAt depthPixels position
        context = label ++ " at " ++ show position
    unless (length actualColor == 4 && and (zipWith close8 actualColor (rgba expectedColor))) $
      fail (context ++ " expected RGBA " ++ show (rgba expectedColor) ++ ", observed " ++ show actualColor)
    case actualDepth of
      [coarse, fine, clear, 255] -> do
        let depth = (fromIntegral coarse + fromIntegral fine / 255) / 255
            expectedClear = if expectedDepth == 1 then 255 else 0
        unless (abs (depth - expectedDepth) <= 2e-5 && clear == expectedClear) $
          fail (context ++ " expected depth " ++ show (expectedDepth, expectedClear)
            ++ ", observed " ++ show (depth, clear))
      _ -> fail (context ++ " invalid depth encoding " ++ show actualDepth)
  where
    nearDistance = realToFrac near
    project d = far/(far - nearDistance) - (nearDistance/(far - nearDistance)) * (far/d)
    tint (Color r g b a) = Color g b r a
    rgba :: Color -> [Word8]
    rgba (Color r g b a) = map (round . (*255)) [r,g,b,a]
    close8 :: Word8 -> Word8 -> Bool
    close8 a b = abs (fromIntegral a - fromIntegral b :: Int) <= 1

sceneAt :: Scene -> (Int, Int) -> (Color, Maybe Double)
sceneAt (Scene background rectangles) (x,y) = foldl closest (background, Nothing) rectangles
  where
    closest nearest@(_, prior) (Rectangle left top right bottom distance color)
      | left <= x && x < right && top <= y && y < bottom && maybe True (> d) prior = (color, Just d)
      | otherwise = nearest
      where d = realToFrac distance

pixelAt :: FramePixels -> (Int, Int) -> [Word8]
pixelAt pixels (x,y) = BS.unpack (BS.take 4 (BS.drop (4 * (y * width + x)) (pixelRGBA8 pixels)))

savePng :: FilePath -> FramePixels -> IO ()
savePng path pixels = do
  image <- convert (rgbaImage (pixelWidth pixels) (pixelHeight pixels) (pixelRGBA8 pixels))
  BS.writeFile path (encodePng image)

convert :: Show e => Either e a -> IO a
convert = either (fail . show) pure
