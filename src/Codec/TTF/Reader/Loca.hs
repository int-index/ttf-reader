module Codec.TTF.Reader.Loca
  ( Loca,
    readLoca,
    lookupGlyphRange,
  ) where

import Control.DeepSeq
import Control.Exception
import Control.Monad.ST
import Data.ByteString (ByteString)
import Data.Functor.Classes
import Data.Primitive.PrimArray
import GHC.IsList

import Codec.TTF.Reader.CMap (GlyphId)
import Codec.TTF.Reader.Common
import Codec.TTF.Reader.Head (IndexToLocFormat(..))

data Loca = MkLoca (PrimArray Int)
  deriving Eq

instance NFData Loca where
  rnf (MkLoca offsets) = rnf offsets

instance IsList Loca where
  type Item Loca = Int
  toList (MkLoca offsets) = toList offsets
  fromList = validLoca . fromList

instance Show Loca where
  showsPrec =
    showsUnaryWith
      (\p loca -> showsPrec p (toList loca))
      "fromList"

validLoca :: PrimArray Int -> Loca
validLoca offsets =
  if nonNegative && ascending then
    MkLoca offsets
  else
    throw MalformedTTF
  where
    size = sizeofPrimArray offsets
    nonNegative = size == 0 || indexPrimArray offsets 0 >= 0
    ascending =
      and
        [ indexPrimArray offsets i <= indexPrimArray offsets (i + 1)
        | i <- [0 .. size - 2]
        ]

readLoca :: IndexToLocFormat -> Int -> ByteString -> Loca
readLoca format numGlyphs bs =
  if numGlyphs < 0 then
    throw MalformedTTF
  else
    validLoca offsets
  where
    count = numGlyphs + 1

    offsets =
      case format of
        ShortOffsets ->
          generate \i -> 2 * word16_to_int (unsafeReadAtIndex @Word16 0 i shortOffsets)
        LongOffsets ->
          generate \i -> word32_to_int (unsafeReadAtIndex @Word32 0 i longOffsets)

    shortOffsets = expectMinLength (2 * count) bs
    longOffsets = expectMinLength (4 * count) bs

    generate :: (Int -> Int) -> PrimArray Int
    generate readOffset =
      runST do
        buf <- newPrimArray count
        forIndices count \i ->
          writePrimArray buf i (readOffset i)
        unsafeFreezePrimArray buf

lookupGlyphRange :: Loca -> GlyphId -> Maybe (Int, Int)
lookupGlyphRange (MkLoca offsets) glyphId =
  if glyphId >= 0 && glyphId < sizeofPrimArray offsets - 1 then
    Just (start, indexPrimArray offsets (glyphId + 1) - start)
  else
    Nothing
  where
    start = indexPrimArray offsets glyphId
