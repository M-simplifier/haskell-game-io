{-# LANGUAGE OverloadedStrings #-}

-- | Project the same frame-indexed stereo score into the live mixer or a
-- WAVE file. Neither operation opens a device. For a chunk at frame @k@,
-- pass @\i -> score (k + i)@. The clock, including any mapping from
-- simulation time to source frames, belongs to the caller.
module GameIO.Audio.Score
  ( StereoSample (..)
  , renderStereo
  , writeWave
  ) where

import Control.Exception (throwIO)
import Control.Monad (when)
import Data.Binary.Put (putByteString, putWord16le, putWord32le, runPut)
import Data.Bits (shiftR)
import Data.ByteString.Lazy qualified as BL
import Data.Word (Word8, Word32)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (pokeElemOff)
import GameIO.Audio.PCM (PCM, clipSample, newPCM)
import GameIO.Audio.Types (AudioError (..), Channels (Stereo), validateSampleRate)
import System.IO (IOMode (WriteMode), hPutBuf, withBinaryFile)

-- | One frame, left then right. Finite values saturate to [-1,1] at both
-- destinations. A nonfinite value raises 'InvalidSample' with its zero-based
-- /interleaved/ index, just as in @GameIO.Audio.generatePCM@.
data StereoSample = StereoSample !Float !Float
  deriving (Eq, Show)

-- | Sample rate (Hz), positive frame count and score. Visit each frame
-- starting at zero once, even when both channels share expensive synthesis.
renderStereo :: Int -> Int -> (Int -> StereoSample) -> IO PCM
renderStereo rate frames score =
  newPCM rate Stereo frames $ \output _ ->
    render 0 frames score (pokeElemOff output)

-- | Write signed PCM16 stereo at the given rate (Hz) in bounded blocks.
-- Samples are scaled by 32768, rounded to nearest (ties to even), and
-- saturated at 32767. Invalid rates and non-positive or RIFF-oversized
-- frame counts fail before opening the file. A sample or IO failure while
-- streaming can leave a partial file.
writeWave :: FilePath -> Int -> Int -> (Int -> StereoSample) -> IO ()
writeWave path rate frames score = do
  either throwIO pure (validateSampleRate rate)
  when (frames <= 0 || toInteger frames * 4 + 36 > toInteger (maxBound :: Word32)) $
    throwIO (InvalidFrameCount frames)
  withBinaryFile path WriteMode $ \handle -> do
    BL.hPut handle header
    allocaArray (4 * blockSize) $ \buffer -> do
      let put i value = do
            let n = min 32767 (round (value * 32768) :: Int)
            pokeElemOff buffer (2*i) (fromIntegral n :: Word8)
            pokeElemOff buffer (2*i+1) (fromIntegral (n `shiftR` 8))
          loop !start = when (start < frames) $ do
            let count = min blockSize (frames - start)
            render start count score put
            hPutBuf handle buffer (4 * count)
            loop (start + count)
      loop 0
  where
    blockSize = 4096
    bytes = 4 * fromIntegral frames
    header = runPut $ do
      putByteString "RIFF"
      putWord32le (36 + bytes)
      putByteString "WAVEfmt "
      putWord32le 16
      putWord16le 1
      putWord16le 2
      putWord32le (fromIntegral rate)
      putWord32le (4 * fromIntegral rate)
      putWord16le 4
      putWord16le 16
      putByteString "data"
      putWord32le bytes

render :: Int -> Int -> (Int -> StereoSample) -> (Int -> Float -> IO ()) -> IO ()
render start count score store = loop 0
  where
    checked !i !value
      | isNaN value || isInfinite value = throwIO (InvalidSample (2*start + i))
      | otherwise = store i (clipSample value)
    loop !index
      | index >= count = pure ()
      | otherwise = case score (start + index) of
          StereoSample left right -> do
            checked (2*index) left
            checked (2*index+1) right
            loop (index + 1)
{-# INLINE render #-}
