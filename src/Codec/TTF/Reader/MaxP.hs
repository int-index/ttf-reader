module Codec.TTF.Reader.MaxP
  ( readNumGlyphs
  ) where

import Control.Exception
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS.U

import Codec.TTF.Reader.Common

readNumGlyphs :: ByteString -> Int
readNumGlyphs bs =
  if BS.length bs < maxpHeader_min_size then
    throw MalformedTTF
  else
    let
      bs_at_version   = bs
      bs_at_numGlyphs = BS.U.unsafeDrop version_size bs_at_version
      version   = unsafeReadWord32 bs_at_version
      numGlyphs = fromIntegral (unsafeReadWord16 bs_at_numGlyphs)
    in
      case version of
        0x00005000 -> numGlyphs
        0x00010000 -> numGlyphs
        _          -> throw MalformedTTF
  where
    maxpHeader_min_size =
      version_size +
      numGlyphs_size
    version_size   = 4 -- Version16Dot16
    numGlyphs_size = 2 -- uint16