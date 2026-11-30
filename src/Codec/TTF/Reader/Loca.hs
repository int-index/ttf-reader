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
  fromList = MkLoca . fromList

instance Show Loca where
  showsPrec =
    showsUnaryWith
      (\p loca -> showsPrec p (toList loca))
      "fromList"

readLoca :: IndexToLocFormat -> Int -> ByteString -> Loca
readLoca format numGlyphs bs =
  if ascending offsets then
    MkLoca offsets
  else
    throw MalformedTTF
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

    ascending arr =
      and
        [ indexPrimArray arr i <= indexPrimArray arr (i + 1)
        | i <- [0 .. sizeofPrimArray arr - 2]
        ]

lookupGlyphRange :: Loca -> GlyphId -> Maybe (Int, Int)
lookupGlyphRange (MkLoca offsets) glyphId =
  if glyphId >= 0 && glyphId + 1 < sizeofPrimArray offsets then
    Just (start, indexPrimArray offsets (glyphId + 1) - start)
  else
    Nothing
  where
    start = indexPrimArray offsets glyphId
