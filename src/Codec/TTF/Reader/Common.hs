{-# LANGUAGE MagicHash #-}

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
import Data.ByteString (ByteString)
import qualified Data.ByteString.Internal as BS.I
import GHC.Ptr (Ptr(Ptr))
import GHC.Word (Word16(W16#), Word32(W32#), byteSwap16, byteSwap32)
import GHC.Exts (indexWord16OffAddr#, indexWord32OffAddr#)

data TTFException =
    MalformedTTF     -- | The font file does not adhere to the specification
  | UnsupportedTTF   -- | The font file uses a feature not supported by this implementation
  deriving Show

instance Exception TTFException

-- Safety condition: the ByteString must contain at least 2 bytes
unsafeReadWord16 :: ByteString -> Word16
unsafeReadWord16 (BS.I.BS fptr _) =
  BS.I.accursedUnutterablePerformIO $
    BS.I.unsafeWithForeignPtr fptr $ \(Ptr addr) ->
      return (byteSwap16 (W16# (indexWord16OffAddr# addr 0#)))
{-# INLINE unsafeReadWord16 #-}

-- Safety condition: the ByteString must contain at least 2 bytes
unsafeReadInt16 :: ByteString -> Int16
unsafeReadInt16 bs = fromIntegral (unsafeReadWord16 bs)
{-# INLINE unsafeReadInt16 #-}

-- Safety condition: the ByteString must contain at least 4 bytes
unsafeReadWord32 :: ByteString -> Word32
unsafeReadWord32 (BS.I.BS fptr _) =
  BS.I.accursedUnutterablePerformIO $
    BS.I.unsafeWithForeignPtr fptr $ \(Ptr addr) ->
      return (byteSwap32 (W32# (indexWord32OffAddr# addr 0#)))
{-# INLINE unsafeReadWord32 #-}

forIndices :: forall m. Monad m => Int -> (Int -> m ()) -> m ()
forIndices n cont = go 0
  where
    go :: Int -> m ()
    go i = when (i < n) do
      cont i
      go (i+1)
{-# INLINE forIndices #-}