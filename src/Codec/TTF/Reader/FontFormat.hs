module Codec.TTF.Reader.FontFormat
  ( FontFormat(..),
    readFontFormat,
  ) where

import Control.DeepSeq (NFData(..), rwhnf)
import Control.Exception (throw)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import Codec.TTF.Reader.Common

data FontFormat = TrueType | OpenType
  deriving (Eq, Ord, Show)

instance NFData FontFormat where
  rnf = rwhnf

readFontFormat :: ByteString -> Maybe FontFormat
readFontFormat bs =
  if BS.length bs < 4 then
    throw MalformedTTF
  else
    case unsafeReadWord32 bs of   -- sfntVersion
      0x00010000 -> Just TrueType
      0x74727565 -> Just TrueType
      0x4F54544F -> Just OpenType
      _          -> Nothing
