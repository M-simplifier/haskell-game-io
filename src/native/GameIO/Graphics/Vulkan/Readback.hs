{-# LANGUAGE PatternSynonyms #-}

-- Device copies finish into a slot-local mapped buffer. Only independently
-- owned CPU bytes may outlive that slot, even if the ticket is polled late.
module GameIO.Graphics.Vulkan.Readback
  ( FramePixels(..)
  , Readback
  , readbackSubmission
  , readbackOwner
  , completedPixels
  , Capture
  , captureBuffer
  , captureTicket
  , prepareCapture
  , finishCapture
  ) where

import Control.Exception (throwIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.IORef
import Data.Unique (Unique)
import Foreign
import GameIO.Graphics.Vulkan.Raw
import GameIO.Graphics.Vulkan.Resources

-- | Four bytes per pixel in RGBA order, top row first and no row padding.
data FramePixels = FramePixels
  { pixelWidth :: !Int
  , pixelHeight :: !Int
  , pixelRGBA8 :: !BS.ByteString
  } deriving (Eq, Show)

-- | A durable ticket. It never exposes a live Vulkan pointer.
data Readback = Readback !Unique !Word64 !(IORef (Maybe FramePixels))

readbackSubmission :: Readback -> Word64
readbackSubmission (Readback _ index _) = index

readbackOwner :: Readback -> Unique
readbackOwner (Readback owner _ _) = owner

completedPixels :: Readback -> IO (Maybe FramePixels)
completedPixels (Readback _ _ result) = readIORef result

data Capture = Capture
  { captureBuffer :: !Buffer
  , captureTicket :: !Readback
  , finishCapture :: !(IO ())
  }

-- The reservation and completion callback stay in the renderer. The ticket
-- references only the result cell, never this callback or its mapped buffer.
prepareCapture :: Unique -> Word64 -> (Word64 -> IO MappedBuffer)
               -> Word32 -> Word32 -> Word32 -> IO Capture
prepareCapture owner index reserve format w h = do
  (bytesPerPixel, convert) <- case format of
    VK_FORMAT_R8G8B8A8_UNORM -> pure (4, copyRGBA)
    VK_FORMAT_B8G8R8A8_UNORM -> pure (4, copyBGRA)
    VK_FORMAT_R16G16B16A16_SFLOAT -> pure (8, copyHalf)
    _ -> throwIO (VulkanInvariantViolation "unsupported capture format")
  let pixels = toInteger w * toInteger h
  let bytes = pixels * bytesPerPixel
  if bytes <= 0 || bytes > toInteger (maxBound :: Int)
    then throwIO (VulkanInvariantViolation "capture exceeds host address space")
    else do
      target <- reserve (fromInteger bytes)
      result <- newIORef Nothing
      let finish = do
            rgba <- convert (mappedAddress target) (fromInteger pixels)
            let !snapshot = FramePixels (fromIntegral w) (fromIntegral h) rgba
            writeIORef result (Just snapshot)
      pure (Capture (mappedBuffer target) (Readback owner index result) finish)

copyRGBA, copyBGRA, copyHalf :: Ptr () -> Int -> IO BS.ByteString
copyRGBA source pixels = BS.packCStringLen (castPtr source, pixels * 4)
copyBGRA source pixels = BSI.create (pixels * 4) $ \out -> do
  -- A readback heap need not be cached. Swizzle the copied CPU bytes.
  copyBytes out (castPtr source) (pixels * 4)
  let wordsOut = castPtr out :: Ptr Word32
      swap !index
        | index == pixels = pure ()
        | otherwise = do
            bgra <- peekElemOff wordsOut index
            let rgba = (bgra .&. 0xff00ff00) .|.
                  shiftL (bgra .&. 0x000000ff) 16 .|.
                  shiftR (bgra .&. 0x00ff0000) 16
            pokeElemOff wordsOut index rgba
            swap (index + 1)
  swap 0
copyHalf source pixels = BSI.create (pixels * 4) $ \out -> do
  let halves = castPtr source :: Ptr Word16
      convert !index
        | index == pixels * 4 = pure ()
        | otherwise = do
            sample <- peekElemOff halves index
            pokeElemOff out index (BS.index halfTable (fromIntegral sample))
            convert (index + 1)
  convert 0

-- A complete binary16 -> UNORM8 conversion table. This path deliberately
-- applies no transfer curve or tone mapper. Round to nearest, ties to even.
halfTable :: BS.ByteString
halfTable = BS.pack (map encode [0 .. 65535 :: Int])
  where
    encode sample
      | sample > 0x7c00 = 0 -- NaNs and negative values, including -infinity
      | sample >= 0x3c00 = 255
      | power < 6 = 0
      | otherwise =
          let numerator = (1024 + (sample .&. 1023)) * 255
              denominator = bit (25 - power)
              (integral, remainder) = numerator `quotRem` denominator
              roundUp = 2 * remainder > denominator || (2 * remainder == denominator && odd integral)
          in fromIntegral (if roundUp then integral + 1 else integral)
      where
        power = sample `shiftR` 10
