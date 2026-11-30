module Codec.TTF.Reader.Head (
  readUnitsPerEm,
  IndexToLocFormat(..),
  readIndexToLocFormat,
) where


import Control.DeepSeq (NFData(..), rwhnf)
import Control.Exception (throw)
import Data.ByteString (ByteString)
import Codec.TTF.Reader.Common
import qualified Codec.TTF.Reader.Schema.Head as S

readUnitsPerEm :: ByteString -> Int
readUnitsPerEm bs = unitsPerEm where
  bs_at_head = expectRecord @S.Head bs
  unitsPerEm = word16_to_int bs_at_head.unitsPerEm

data IndexToLocFormat = ShortOffsets | LongOffsets
  deriving (Eq, Ord, Show)

instance NFData IndexToLocFormat where
  rnf = rwhnf

readIndexToLocFormat :: ByteString -> IndexToLocFormat
readIndexToLocFormat bs =
  case bs_at_head.indexToLocFormat of
    0 -> ShortOffsets
    1 -> LongOffsets
    _ -> throw MalformedTTF
  where
    bs_at_head = expectRecord @S.Head bs
