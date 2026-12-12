-- | The unmodified graph supplies the timings. A diagnostic view of each
-- attachment is rendered separately, so it cannot perturb the measured work.
module Inspect (runInspect) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.List (intercalate)
import Director (lensName)
import Flight (Shot(..))
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Graph qualified as G
import GameIO.Graphics.Probe
import GameIO.Image qualified as Image
import GameIO.Studio (Value(..), encodeJSON)
import Numeric (showFFloat)
import System.FilePath ((</>))
import System.IO (IOMode(WriteMode), hPutStr, hSetEncoding, utf8, withFile)
import Tidal (Pass, Sampling, pictureWith, withGallery)

type Stage = G.Step Pass Target

runInspect :: Sampling -> (Int,Int) -> Shot -> FilePath -> IO ()
runInspect quality size shot dir = withOffscreenRenderer $ \renderer ->
  withCompositor renderer $ \compositor -> withGallery renderer $ \gallery -> do
    let pic = pictureWith quality gallery size shot
        save name target = do
          FramePixels w h bytes <- photograph compositor size target
          img <- either (fail . show) pure (Image.rgbaImage w h bytes)
          BS.writeFile (dir </> name ++ ".png") (Image.encodePng img)
    plan <- either (fail . show) pure (planPicture Reuse size pic)
    warm <- rehearsalReport compositor size pic
    let stages = pictureSteps plan
        results = zip stages (reportPasses warm)
        gpu = frameGPUNSec (reportMetrics warm)
        saved = pictureSavings plan
    unless (length stages == length (reportPasses warm)
          && all (\(s,m) -> shape s == passExtent m) results) $
      fail "The Vulkan pass list differs from the compiled picture"
    save "Final" pic
    withProbe renderer $ \probe ->
      forM_ stages $ \s -> forM_ (G.stepName s) $ \key -> do
        let shotOf mode = inspectLayer probe size mode key pic
        save (show key) (shotOf Radiance)
        save (show key ++ "-depth") (shotOf Proximity)
        save (show key ++ "-depth24") (shotOf Depth24)
    let report = dir </> "report.ndjson"
        overview = dir </> "index.html"
        summary = Object
          [ ("type", Text "graph"), ("schema", Whole 1)
          , ("view", Text (lensName (shotLens shot))), ("seconds", Number (realToFrac (shotSeconds shot)))
          , ("sampling", Text (show quality)), ("canvas", extent size)
          , ("adapter", Text (rendererAdapterName renderer)), ("warmSubmission", int (frameSubmissionIndex (reportMetrics warm)))
          , ("gpuNSec", maybe Null Number gpu), ("timing", Text "second offscreen rehearsal, no capture")
          , ("targets", int (length (G.slots plan))), ("savedPayloadBytes", Whole saved)
          , ("discarded", Array (map (Text . show) (G.discarded plan)))
          , ("depthEncoding", Text "RGB high byte first, floor(clamp(z,0,1)*16777215), projected depth")
          , ("depthPreview", Text "(1-z)^0.2"), ("layerColor", Text "filmic, exponent 1/2.2")
          , ("passes", Array (map describe results))
          ]
    writeUTF8 report (encodeJSON summary ++ "\n")
    writeUTF8 overview (page results quality shot gpu)
    putStrLn $ encodeJSON $ Object
      [("type",Text "receipt"), ("report",Text report), ("preview",Text overview)
      ,("passes",int (length stages)), ("gpuNSec",maybe Null Number gpu)]

writeUTF8 :: FilePath -> String -> IO ()
writeUTF8 path contents = withFile path WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h contents

label :: Stage -> String
label = maybe "Final" show . G.stepName

shape :: Stage -> (Int,Int)
shape s = case G.stepSlot s of G.Slot (Target _ w h) _ -> (w,h)

int :: Integral n => n -> Value
int = Whole . toInteger

extent :: (Int,Int) -> Value
extent (w,h) = Array [int w, int h]

describe :: (Stage, PassMetrics) -> Value
describe (s,m) = Object
  [ ("stage", Text name), ("index", int (G.stepIndex s)), ("lastReader", int (G.lastReader s))
  , ("reads", Array [Object [("stage",Text (show k)),("attachment",Text (show a))] | (k,a) <- G.stepReads s])
  , ("format", Text (show fmt)), ("extent", extent (passExtent m)), ("slotWithinFormatAndExtent", int slot)
  , ("gpuNSec", maybe Null Number (passGPUNSec m)), ("draws", int (passDrawCalls m))
  , ("instances", int (passInstances m)), ("triangles", int (passTriangles m))
  , ("color", Text (name ++ ".png")), ("depthPreview", depth "-depth.png"), ("depth24", depth "-depth24.png")
  ]
  where
    name = label s
    G.Slot (Target fmt _ _) slot = G.stepSlot s
    depth suffix = maybe Null (const (Text (name ++ suffix))) (G.stepName s)

-- All interpolated text is numeric or from closed application enums.
page :: [(Stage, PassMetrics)] -> Sampling -> Shot -> Maybe Double -> String
page stages quality shot total = unlines
  [ "<!doctype html><html lang=en><meta charset=utf-8><meta name=viewport content='width=device-width,initial-scale=1'>"
  , "<title>Tidal Glass / Frame inspection</title><style>"
  , "body{background:#111413;color:#f9f6ee;font:16px/1.5 system-ui;margin:4vw auto;width:92%;max-width:1440px}"
  , "a{color:#9ae2e1}p,small{color:#ccc}h1{letter-spacing:-.05em;font-size:clamp(42px,7vw,108px);line-height:1;margin:.25em 0}"
  , "h2{margin:0;font-weight:500}section{border-top:1px solid #52605c;margin-top:2em;padding-top:1em}"
  , "figure{margin:0;min-width:0}img{display:block;width:100%}figcaption{margin:4px 0 1em;color:#cee}"
  , "div{display:flex;gap:1vw}div>*{flex:1}small{font-family:monospace}b{color:#ff7657}@media(max-width:700px){div{display:block}}"
  , "</style><main><small>HASKELL GAME IO &nbsp; / &nbsp; " ++ show quality ++ "</small><h1>Tidal Glass</h1>"
  , "<p>" ++ lensName (shotLens shot) ++ " &middot; " ++ show (shotSeconds shot) ++ " s &middot; " ++ milliseconds total
      ++ " &middot; <a href='report.ndjson'>Graph data</a> &middot; <a href='scene.take'>Input</a></p>"
  , pictureLink "Final" "Final frame"
  , "<p>GPU times are from the second rehearsal without capture. Pass intervals may overlap. "
      ++ "Preview images use the output size. HDR previews use a film curve. Nearer depth appears brighter.</p>"
  , concatMap panel stages
  , "</main></html>"
  ]
  where
    milliseconds = maybe "GPU time unavailable" (\ns -> showFFloat (Just 3) (ns / 1e6) " ms GPU")
    pictureLink path caption = "<figure><a href='" ++ path ++ ".png'><img alt='" ++ caption
      ++ "' src='" ++ path ++ ".png'></a><figcaption>" ++ caption ++ "</figcaption></figure>"
    panel (s,m) =
      let name = label s
          (w,h) = shape s
          inputs = [show k ++ " " ++ show a | (k,a) <- G.stepReads s]
          readsFrom = if null inputs then "No texture inputs" else intercalate " &middot; " inputs
          images = case G.stepName s of
            Nothing -> ""
            Just _ -> "<div>" ++ pictureLink name "Colour" ++ pictureLink (name ++ "-depth") "Depth"
              ++ "</div><a href='" ++ name ++ "-depth24.png'>Projected depth / RGB24</a>"
      in "<section><h2><b>" ++ show (G.stepIndex s + 1) ++ "</b> &nbsp;" ++ name ++ "</h2><p>"
        ++ show w ++ " &times; " ++ show h ++ " &middot; " ++ milliseconds (passGPUNSec m)
        ++ " &middot; " ++ show (passDrawCalls m) ++ " draws &middot; " ++ show (passTriangles m)
        ++ " triangles<br>" ++ readsFrom ++ "</p>" ++ images ++ "</section>"
