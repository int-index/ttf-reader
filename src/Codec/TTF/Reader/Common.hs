module Codec.TTF.Reader.Common
  ( TTFException(..),
    unsafeReadWord16,
    unsafeReadInt16,
    unsafeReadWord32,
    forIndices,
  ) where

import Control.Exception (Exception)
import Control.Monad (when)
import Data.Int (Int16)
import Data.Word (Word16, Word32)
import Data.Bits (Bits(..))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Unsafe as BS.U

data TTFException =
    MalformedTTF     -- | The font file does not adhere to the specification
  | UnsupportedTTF   -- | The font file uses a feature not supported by this implementation
  deriving Show

instance Exception TTFException

-- Safety condition: the ByteString must contain at least 2 bytes
unsafeReadWord16 :: ByteString -> Word16
unsafeReadWord16 bs =
  let
    b1, b2 :: Word16
    b1 = fromIntegral (BS.U.unsafeIndex bs 0)
    b2 = fromIntegral (BS.U.unsafeIndex bs 1)
  in
    unsafeShiftL b1 8 .|. b2
{-# INLINE unsafeReadWord16 #-}

-- Safety condition: the ByteString must contain at least 2 bytes
unsafeReadInt16 :: ByteString -> Int16
unsafeReadInt16 bs =
  let
    b1, b2 :: Int16
    b1 = fromIntegral (BS.U.unsafeIndex bs 0)
    b2 = fromIntegral (BS.U.unsafeIndex bs 1)
  in
    shiftL b1 8 .|. b2
{-# INLINE unsafeReadInt16 #-}

-- Safety condition: the ByteString must contain at least 4 bytes
unsafeReadWord32 :: ByteString -> Word32
unsafeReadWord32 bs =
  let
    b1, b2, b3, b4 :: Word32
    b1 = fromIntegral (BS.U.unsafeIndex bs 0)
    b2 = fromIntegral (BS.U.unsafeIndex bs 1)
    b3 = fromIntegral (BS.U.unsafeIndex bs 2)
    b4 = fromIntegral (BS.U.unsafeIndex bs 3)
  in
    unsafeShiftL b1 24 .|.   -- 8*3
    unsafeShiftL b2 16 .|.   -- 8*2
    unsafeShiftL b3 8  .|.   -- 8*1
    b4                       -- 8*0
{-# INLINE unsafeReadWord32 #-}

forIndices :: forall m. Monad m => Int -> (Int -> m ()) -> m ()
forIndices n cont = go 0
  where
    go :: Int -> m ()
    go i = when (i < n) do
      cont i
      go (i+1)
{-# INLINE forIndices #-}