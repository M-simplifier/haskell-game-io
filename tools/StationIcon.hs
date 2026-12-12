-- Regenerate the station clock at seven sizes with runghc tools/StationIcon.hs.
module Main (main) where

import Data.ByteString.Builder
import qualified Data.ByteString.Lazy as L
import Data.List (mapAccumL)
import Data.Word (Word8)
main :: IO ()
main = do
  let sizes = [16,24,32,48,64,128,256] :: [Int]
      num = word32LE . fromIntegral
      size n = n*n*4 + div (n+31) 32*4*n
      frame n = mconcat
        [word32LE 40, num n, num (2*n), word16LE 1, word16LE 32, num 0, num (size n)
        ,mconcat (replicate 4 (num 0))
        ,mconcat [ink n i j | j <- [n-1,n-2..0],i<-[0..n-1]]
        ,lazyByteString (L.replicate (fromIntegral (size n-n*n*4)) 0)]
      put pos n = let
          k = 40 + size n
          b = word8 (fromIntegral n)
        in (pos + k,b <> b <> word16LE 0 <> word16LE 1 <> word16LE 32 <> num k <> num pos)
      table = snd $ mapAccumL put (6 + 16*length sizes) sizes
  L.writeFile "site/assets/station.ico" $ toLazyByteString
    (word16LE 0 <> word16LE 1 <> word16LE (fromIntegral (length sizes)) <> mconcat table <> foldMap frame sizes)
ink :: Int -> Int -> Int -> Builder
ink n i j = word8 b <> word8 g <> word8 r <> word8 a
  where
    coord ix f = (fromIntegral ix+f)*72/fromIntegral n - 36 :: Double
    sq x = x*x
    shade u v
      | radius > 35 = Nothing
      | radius > 32 || radius < 3.5 = Just brass
      | radius > 27 = Just navy
      | abs (x+0.18*y) < 1.4 && y <= 4 && y > -23 = Just navy
      | abs (y-0.68*x) < 2 && x <= 3 && x > -14 = Just navy
      | radius > 21 && cos (12 * atan2 x y) > 0.81 = Just navy
      | x+0.35*y > 0 = Just (92,204,246)
      | otherwise = Just (255,188,91)
      where
        x = coord i u
        y = coord j v
        radius = sqrt (sq x + sq y)
        navy = (9,25,47)
        brass = (255,213,118)
    grid = [0.125,0.375,0.625,0.875]
    visible = [p | u<-grid,v<-grid,Just p <- [shade u v]]
    channel :: ((Int,Int,Int) -> Int) -> Word8
    channel pick = fromIntegral $ div (sum (map pick visible)) (max 1 (length visible))
    r = channel (\(x,_,_) -> x)
    g = channel (\(_,x,_) -> x)
    b = channel (\(_,_,x) -> x)
    a = fromIntegral (div (length visible * 255+8) 16)
