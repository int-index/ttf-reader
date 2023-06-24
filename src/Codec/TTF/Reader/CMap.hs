module Codec.TTF.Reader.CMap
  ( CMap,
    GlyphId,
    Int(NoGlyphId),
    lookupGlyphId,
    readCMap,
  ) where

import Data.Word
import Control.Exception
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS.U
import Data.Primitive.PrimArray
import Control.Monad.ST
import Control.DeepSeq
import qualified Data.Char as Char

import Codec.TTF.Reader.Common

type GlyphId = Int

pattern NoGlyphId :: GlyphId   -- .notdef
pattern NoGlyphId = 0

-- Character to Glyph Index Mapping Table
data CMap =
  MkCMapFormat4
    (PrimArray Int)   -- endCodes        (length = segCount, elements sorted in ascending order)
    (PrimArray Int)   -- startCodes      (length = segCount)
    (PrimArray Int)   -- idDeltas        (length = segCount)
    (PrimArray Int)   -- idRangeOffsets  (length = segCount)
    (PrimArray Int)   -- glyphIdArray    (unknown length)
  deriving Show

instance NFData CMap where
  rnf (MkCMapFormat4 a b c d e) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d `seq` rnf e

createCMapFormat4 ::
  Int ->      -- segCount
  Int ->      -- glyphIdCount
  ( forall s.
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    ST s ()
  ) -> CMap
createCMapFormat4 segCount glyphIdCount cont =
  runST do
    buf_endCodes       <- newPrimArray segCount
    buf_startCodes     <- newPrimArray segCount
    buf_idDeltas       <- newPrimArray segCount
    buf_idRangeOffsets <- newPrimArray segCount
    buf_glyphIdArray   <- newPrimArray glyphIdCount
    cont buf_endCodes buf_startCodes buf_idDeltas buf_idRangeOffsets buf_glyphIdArray
    endCodes       <- unsafeFreezePrimArray buf_endCodes
    startCodes     <- unsafeFreezePrimArray buf_startCodes
    idDeltas       <- unsafeFreezePrimArray buf_idDeltas
    idRangeOffsets <- unsafeFreezePrimArray buf_idRangeOffsets
    glyphIdArray   <- unsafeFreezePrimArray buf_glyphIdArray
    return (MkCMapFormat4 endCodes startCodes idDeltas idRangeOffsets glyphIdArray)

lookupGlyphId :: CMap -> Char -> GlyphId
lookupGlyphId (MkCMapFormat4 endCodes startCodes idDeltas idRangeOffsets glyphIdArray) c =
  if codepoint < modulus then
    find_segment NoGlyphId with_segment 0 segCount
  else
    NoGlyphId  -- not supported by format 4
  where
    modulus = 65536   -- 2^16

    segCount  = sizeofPrimArray endCodes
    codepoint = Char.ord c

    -- Find the index of the first endCode such that endCode >= codepoint.
    find_segment ::
      r ->           -- default value if the search fails
      (Int -> r)  -> -- continuation if the search succeeds
      Int ->    -- lower bound for the binary search (inclusive)
      Int ->    -- upper bound for the binary search (not inclusive)
      r
    find_segment def cont lower upper =
      if lower < upper then
        let
          i = (lower + upper) `div` 2   -- the middle of the search range
          endCode = indexPrimArray endCodes i
        in
          if endCode >= codepoint then
            -- the endCode is good, but what if there is a smaller one?
            -- continue the search to the left but update the fallback to this endCode
            find_segment (cont i) cont lower i
          else
            -- the endCode is too low, continue the search to the right
            find_segment def cont (i + 1) upper
      else
        def

    with_segment :: Int -> GlyphId
    with_segment i =
      if startCode <= codepoint then
        let
          idRangeOffset = indexPrimArray idRangeOffsets i
          idDelta       = indexPrimArray idDeltas       i
        in
          if i == (segCount - 1) && startCode == 0xffff then
            -- the last segment must map 0xffff to the missing glyph according
            -- to the spec, but not all fonts follow the spec, so we must add
            -- a special case
            NoGlyphId
          else if idRangeOffset == 0 then
            (codepoint + idDelta) `rem` modulus
          else
            let
              -- See Note [Mad idRangeOffset arithmetic]
              idRangeIndex  = idRangeOffset `div` 2
              skip          = sizeofPrimArray idRangeOffsets - i
              idRangeIndex0 = idRangeIndex - skip
              localIndex    = codepoint - startCode
              glyphIdIndex  = idRangeIndex0 + localIndex
              inBounds      = glyphIdIndex >= 0 && glyphIdIndex < sizeofPrimArray glyphIdArray
              glyphId
                | inBounds  = indexPrimArray glyphIdArray glyphIdIndex
                | otherwise = throw MalformedTTF
            in
              if glyphId == 0 then
                NoGlyphId
              else
                (glyphId + idDelta) `rem` modulus
      else
        NoGlyphId
      where
        startCode = indexPrimArray startCodes i

{- Note [Mad idRangeOffset arithmetic]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
idRangeOffset is a complete clusterfuck of a value, so let's
undo some of the torturous transformations that were applied to
it before saving it into the file.

1. Divide it by 2, because it is a byte offset and we want an array index.
   Our elements (both in idRangeOffsets and glyphIdArray)
   take 2 bytes in the .ttf, so that is our divisor.

   >    idRangeIndex = idRangeOffset `div` 2

2. Now the fun part. idRangeOffset assumes two things:
      a) idRangeOffsets and glyphIdArray are next to each other in memory
      b) we are indexing glyphIdArray from our current position in idRangeOffsets

    Example:

          current                          target
             ↓                               ↓
      [A, B, C, D, E]  [M, N, O, P, Q, R, S, T, U, V]
       idRangeOffsets  glyphIdArray

    Let us say that our current element is C at i=2.
    If we were indexing glyphIdArray from 0, then our target element T would be at j=7.
    But we index from our current position, so there are three remaining elements [C, D, E]
    in idRangeOffsets that separate us from glyphIdArray.

    The number of those elements is included in idRangeOffset
    (actually, their size in bytes, but we already did the
    conversion at the previous step).

    In order to get back to 0-based indexing, subtract!

    >    skip          = sizeofPrimArray idRangeOffsets - i
    >    idRangeIndex0 = idRangeIndex - skip

3. Finally, we are not mapping codepoints to glyph ids.
   We are mapping codepoint /segments/ to /ranges/ of glyph ids.

   Let us say our codepoint is 544 in the range 540..566.
   Then its index within the range is 4 (localIndex = 544 - 540).

   This index is used within the glyph id range, too.
   >    localIndex   = codepoint - startCode
   >    glyphIdIndex = idRangeIndex0 + localIndex
-}

readCMap :: ByteString -> CMap
readCMap bs =
  if BS.length bs < cmapHeader_size then
    throw MalformedTTF
  else
    let
      numTables          = fromIntegral (unsafeReadWord16 (BS.U.unsafeDrop version_size bs))
      bs_encodingRecords = BS.U.unsafeDrop cmapHeader_size bs
      subtableOffset     = readSubtableOffset numTables bs_encodingRecords
    in
      if BS.length bs < subtableOffset then
        throw MalformedTTF
      else
        readEncodingSubtable (BS.U.unsafeDrop subtableOffset bs)
  where
    cmapHeader_size =
      version_size +
      numTables_size
    version_size   = 2   -- uint16
    numTables_size = 2   -- uint16

readSubtableOffset :: Int -> ByteString -> Int
readSubtableOffset numTables bs =
  if BS.length bs < (numTables * encodingRecord_size) then
    throw MalformedTTF
  else
    find_unicode_subtable 0
  where

    -- Linear search to find the first Unicode subtable.
    find_unicode_subtable i =
      if i < numTables then
        let
          bs_at_platformID     = BS.U.unsafeDrop (i * encodingRecord_size) bs
          bs_at_encodingID     = BS.U.unsafeDrop platformID_size bs_at_platformID
          bs_at_subtableOffset = BS.U.unsafeDrop encodingID_size bs_at_encodingID
          ----------------------
          platformID = unsafeReadWord16 bs_at_platformID
          encodingID = unsafeReadWord16 bs_at_encodingID
          subtableOffset = fromIntegral (unsafeReadWord32 bs_at_subtableOffset)
        in
          if isUnicodeSubtable platformID encodingID then
            subtableOffset
          else
            find_unicode_subtable (i+1)
      else
        throw UnsupportedTTF

    encodingRecord_size =
      platformID_size +
      encodingID_size +
      subtableOffset_size
    platformID_size     = 2   -- uint16
    encodingID_size     = 2   -- uint16
    subtableOffset_size = 4   -- Offset32

isUnicodeSubtable :: Word16 -> Word16 -> Bool
isUnicodeSubtable platformID encodingID =
  (platformID == 0 && encodingID >= 0 && encodingID <= 4) ||
  (platformID == 3 && encodingID == 1)

readEncodingSubtable :: ByteString -> CMap
readEncodingSubtable bs =
  if BS.length bs < format_size then
    throw MalformedTTF
  else
    let format = unsafeReadWord16 bs in
    case format of
      4 -> readEncodingSubtableFormat4 bs
      _ -> throw UnsupportedTTF
  where
    format_size = 2   -- uint16

readEncodingSubtableFormat4 :: ByteString -> CMap
readEncodingSubtableFormat4 bs =
  if BS.length bs < format4_header_size then
    throw MalformedTTF
  else
    let
      bs_at_segCountX2 = BS.U.unsafeDrop (format_size + length_size + language_size) bs
      segCountX2 = fromIntegral (unsafeReadWord16 bs_at_segCountX2)
      segCount   = segCountX2 `div` 2
    in
    -- Now we know the segCount
    let
      format4_segments_size =
        endCodes_size +
        reservedPad_size +
        startCodes_size +
        idDeltas_size +
        idRangeOffsets_size
      endCodes_size       = segCountX2   -- uint16[segCount]
      reservedPad_size    = 2            -- uint16
      startCodes_size     = segCountX2   -- uint16[segCount]
      idDeltas_size       = segCountX2   -- int16[segCount]
      idRangeOffsets_size = segCountX2   -- uint16[segCount]
    in
      if BS.length bs < (format4_header_size + format4_segments_size) then
        throw MalformedTTF
      else
        -- Now it is safe to read the segments
        let
          bs_at_endCodes       = BS.U.unsafeDrop format4_header_size bs
          bs_at_startCodes     = BS.U.unsafeDrop (endCodes_size + reservedPad_size) bs_at_endCodes
          bs_at_idDeltas       = BS.U.unsafeDrop startCodes_size bs_at_startCodes
          bs_at_idRangeOffsets = BS.U.unsafeDrop idDeltas_size bs_at_idDeltas
          bs_at_glyphIdArray   = BS.U.unsafeDrop idRangeOffsets_size bs_at_idRangeOffsets

          -- The rest of the ByteString stores the glyphIdArray
          glyphId_size         = 2   -- uint16
          glyphIdCount         = BS.length bs_at_glyphIdArray `quot` glyphId_size
        in
          createCMapFormat4 segCount glyphIdCount
            \buf_endCodes buf_startCodes buf_idDeltas buf_idRangeOffsets buf_glyphIdArray -> do
              let endCode_size       = 2   -- uint16
                  startCode_size     = 2   -- uint16
                  idDelta_size       = 2   -- int16
                  idRangeOffset_size = 2   -- uint16
              forIndices segCount \i -> do
                let bs_at_endCode       = BS.U.unsafeDrop (i * endCode_size)       bs_at_endCodes
                    bs_at_startCode     = BS.U.unsafeDrop (i * startCode_size)     bs_at_startCodes
                    bs_at_idDelta       = BS.U.unsafeDrop (i * idDelta_size)       bs_at_idDeltas
                    bs_at_idRangeOffset = BS.U.unsafeDrop (i * idRangeOffset_size) bs_at_idRangeOffsets
                -------------------------
                let endCode       = fromIntegral (unsafeReadWord16 bs_at_endCode)
                    startCode     = fromIntegral (unsafeReadWord16 bs_at_startCode)
                    idDelta       = fromIntegral (unsafeReadInt16  bs_at_idDelta)
                    idRangeOffset = fromIntegral (unsafeReadWord16 bs_at_idRangeOffset)
                writePrimArray buf_endCodes       i endCode
                writePrimArray buf_startCodes     i startCode
                writePrimArray buf_idDeltas       i idDelta
                writePrimArray buf_idRangeOffsets i idRangeOffset
              forIndices glyphIdCount \i -> do
                let bs_at_glyphId = BS.U.unsafeDrop (i * glyphId_size) bs_at_glyphIdArray
                    glyphId       = fromIntegral (unsafeReadWord16 bs_at_glyphId)
                writePrimArray buf_glyphIdArray i glyphId
  where
    format4_header_size =
      format_size +
      length_size +
      language_size +
      segCountX2_size +
      searchRange_size +
      entrySelector_size +
      rangeShift_size
    format_size        = 2   -- uint16
    length_size        = 2   -- uint16
    language_size      = 2   -- uint16
    segCountX2_size    = 2   -- uint16
    searchRange_size   = 2   -- uint16
    entrySelector_size = 2   -- uint16
    rangeShift_size    = 2   -- uint16