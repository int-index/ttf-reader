-- | Read information from a TTF file.
module Codec.TTF.Reader
  ( FontFormat(..),
    readFontFormat,
    TableTag(..),
    TableRecords,
    lookupTableRecord,
    getTableData,
    TableRecord(NoTableRecord, ..),
    readTableDirectory,
    CMap,
    lookupGlyphId,
    readCMap,
    readNumGlyphs,
    Kern,
    lookupKern,
    readKern,
  ) where

import Data.Word
import Data.Int
import Data.Bits
import Control.Exception
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS.U
import Data.Primitive.PrimArray
import Control.Monad
import Control.Monad.ST
import Control.DeepSeq
import Data.List (sortBy)
import Data.Functor.Classes
import Data.Foldable (for_)
import GHC.IsList
import qualified Data.Char as Char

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

-- Safety condition: the ByteString must contain at least 2 bytes
unsafeReadInt16 :: ByteString -> Int16
unsafeReadInt16 bs =
  let
    b1, b2 :: Int16
    b1 = fromIntegral (BS.U.unsafeIndex bs 0)
    b2 = fromIntegral (BS.U.unsafeIndex bs 1)
  in
    shiftL b1 8 .|. b2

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

{- HLINT ignore "Use camelCase" -}
data TableTag =
    TableTag_cmap
  | TableTag_head
  | TableTag_hhea
  | TableTag_hmtx
  | TableTag_maxp
  | TableTag_name
  | TableTag_OS_2   -- "OS/2"
  | TableTag_post
  | TableTag_cvt
  | TableTag_fpgm
  | TableTag_glyf
  | TableTag_loca
  | TableTag_prep
  | TableTag_gasp
  | TableTag_CFF
  | TableTag_CFF2
  | TableTag_VORG
  | TableTag_SVG
  | TableTag_EBDT
  | TableTag_EBLC
  | TableTag_EBSC
  | TableTag_CBDT
  | TableTag_CBLC
  | TableTag_sbix
  | TableTag_BASE
  | TableTag_GDEF
  | TableTag_GPOS
  | TableTag_GSUB
  | TableTag_JSTF
  | TableTag_MATH
  | TableTag_avar
  | TableTag_cvar
  | TableTag_fvar
  | TableTag_gvar
  | TableTag_HVAR
  | TableTag_MVAR
  | TableTag_STAT
  | TableTag_VVAR
  | TableTag_COLR
  | TableTag_CPAL
  | TableTag_DSIG
  | TableTag_hdmx
  | TableTag_kern
  | TableTag_LTSH
  | TableTag_MERG
  | TableTag_meta
  | TableTag_PCLT
  | TableTag_VDMX
  | TableTag_vhea
  | TableTag_vmtx
  deriving (Eq, Ord, Enum, Bounded, Show)

instance NFData TableTag where
  rnf = rwhnf

tableTagCount :: Int
tableTagCount = fromEnum (maxBound :: TableTag) + 1

matchTableTag :: Word32 -> Maybe TableTag
matchTableTag tag =
  -- Generated with: runhaskell utils/TagLits.hs
  case tag of
    0x636d6170 -> Just TableTag_cmap
    0x68656164 -> Just TableTag_head
    0x68686561 -> Just TableTag_hhea
    0x686d7478 -> Just TableTag_hmtx
    0x6d617870 -> Just TableTag_maxp
    0x6e616d65 -> Just TableTag_name
    0x4f532f32 -> Just TableTag_OS_2
    0x706f7374 -> Just TableTag_post
    0x63767420 -> Just TableTag_cvt
    0x6670676d -> Just TableTag_fpgm
    0x676c7966 -> Just TableTag_glyf
    0x6c6f6361 -> Just TableTag_loca
    0x70726570 -> Just TableTag_prep
    0x67617370 -> Just TableTag_gasp
    0x43464620 -> Just TableTag_CFF
    0x43464632 -> Just TableTag_CFF2
    0x564f5247 -> Just TableTag_VORG
    0x53564720 -> Just TableTag_SVG
    0x45424454 -> Just TableTag_EBDT
    0x45424c43 -> Just TableTag_EBLC
    0x45425343 -> Just TableTag_EBSC
    0x43424454 -> Just TableTag_CBDT
    0x43424c43 -> Just TableTag_CBLC
    0x73626978 -> Just TableTag_sbix
    0x42415345 -> Just TableTag_BASE
    0x47444546 -> Just TableTag_GDEF
    0x47504f53 -> Just TableTag_GPOS
    0x47535542 -> Just TableTag_GSUB
    0x4a535446 -> Just TableTag_JSTF
    0x4d415448 -> Just TableTag_MATH
    0x61766172 -> Just TableTag_avar
    0x63766172 -> Just TableTag_cvar
    0x66766172 -> Just TableTag_fvar
    0x67766172 -> Just TableTag_gvar
    0x48564152 -> Just TableTag_HVAR
    0x4d564152 -> Just TableTag_MVAR
    0x53544154 -> Just TableTag_STAT
    0x56564152 -> Just TableTag_VVAR
    0x434f4c52 -> Just TableTag_COLR
    0x4350414c -> Just TableTag_CPAL
    0x44534947 -> Just TableTag_DSIG
    0x68646d78 -> Just TableTag_hdmx
    0x6b65726e -> Just TableTag_kern
    0x4c545348 -> Just TableTag_LTSH
    0x4d455247 -> Just TableTag_MERG
    0x6d657461 -> Just TableTag_meta
    0x50434c54 -> Just TableTag_PCLT
    0x56444d58 -> Just TableTag_VDMX
    0x76686561 -> Just TableTag_vhea
    0x766d7478 -> Just TableTag_vmtx
    _          -> Nothing   -- See Note [Unrecognized table tags]

{- Note [Unrecognized table tags]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Some fonts contain non-standard table tags that we do not support.
For example, FontForge can generate "TeX" and "FFTM" tables.
Rather than abort parsing, we choose to ignore unrecognized tables.
-}

data TableRecord =
  MkTableRecord {
    offset :: Int,
    length :: Int    -- Invariant: (offset == 0) implies (length == 0)
  }
  deriving (Eq, Show)

-- The offset is never 0 in an actual table record, so we can abuse this field
-- to indicate a missing table
pattern NoTableRecord :: TableRecord
pattern NoTableRecord <- ((.offset) -> 0)
  where NoTableRecord = noTableRecord

noTableRecord :: TableRecord
noTableRecord = MkTableRecord 0 0

data TableRecords =
  MkTableRecords
    (PrimArray Int)   -- offset components
      -- exactly tableTagCount elements,
      -- the 0 offset indicates a missing table
    (PrimArray Int)   -- length components
      -- exactly tableTagCount elements,
      -- 0 if the corresponding offset is 0
  deriving Eq

instance NFData TableRecords where
  rnf (MkTableRecords a b) = rnf a `seq` rnf b

lookupTableRecord :: TableRecords -> TableTag -> TableRecord
lookupTableRecord tableRecords tag =
  MkTableRecord {
    offset = indexPrimArray offset_components i,
    length = indexPrimArray length_components i
  }
  where
    (MkTableRecords offset_components length_components) = tableRecords
    i = fromEnum tag

-- Sorted by offset
tableRecordsToList :: TableRecords -> [(TableTag, Int, Int)]
tableRecordsToList tableRecords =
  sortBy (\(_, offset1, _) (_, offset2, _) -> compare offset1 offset2) $
    [
      (tag, tableRecord.offset, tableRecord.length)
        | tag <- [minBound..maxBound],
          let tableRecord = lookupTableRecord tableRecords tag,
          tableRecord.offset /= 0
    ]

createTableRecords :: (forall s. MutablePrimArray s Int -> MutablePrimArray s Int -> ST s ()) -> TableRecords
createTableRecords cont =
  runST do
    buf_offset_components <- newPrimArray tableTagCount
    buf_length_components <- newPrimArray tableTagCount
    setPrimArray buf_offset_components 0 tableTagCount 0
    setPrimArray buf_length_components 0 tableTagCount 0
    cont buf_offset_components buf_length_components
    offset_components <- unsafeFreezePrimArray buf_offset_components
    length_components <- unsafeFreezePrimArray buf_length_components
    return (MkTableRecords offset_components length_components)

tableRecordsFromList :: [(TableTag, Int, Int)] -> TableRecords
tableRecordsFromList triples =
  createTableRecords \buf_offset_component buf_length_component -> do
    for_ triples \(tableTag, tableRecord_offset, tableRecord_length) -> do
      let buf_pos = fromEnum tableTag
      writePrimArray buf_offset_component buf_pos tableRecord_offset
      writePrimArray buf_length_component buf_pos tableRecord_length

instance IsList TableRecords where
  type Item TableRecords = (TableTag, Int, Int)
  toList = tableRecordsToList
  fromList = tableRecordsFromList

instance Show TableRecords where
  showsPrec =
    showsUnaryWith
      (\p tableRecords -> showsPrec p (toList tableRecords))
      "fromList"

readTableDirectory :: ByteString -> TableRecords
readTableDirectory bs =
  if BS.length bs < tableDirectoryHeader_size then
    throw MalformedTTF
  else
    let
      numTables       = fromIntegral (unsafeReadWord16 (BS.U.unsafeDrop sfntVersion_size bs))
      bs_tableRecords = BS.U.unsafeDrop tableDirectoryHeader_size bs
    in
      readTableRecords numTables bs_tableRecords
  where
    sfntVersion_size   = 4    -- uint32
    numTables_size     = 2    -- uint16
    searchRange_size   = 2    -- uint16
    entrySelector_size = 2    -- uint16
    rangeShift_size    = 2    -- uint16
    tableDirectoryHeader_size =
      sfntVersion_size   +
      numTables_size     +
      searchRange_size   +
      entrySelector_size +
      rangeShift_size

forIndices :: forall m. Monad m => Int -> (Int -> m ()) -> m ()
forIndices n cont = go 0
  where
    go :: Int -> m ()
    go i = when (i < n) do
      cont i
      go (i+1)

readTableRecords :: Int -> ByteString -> TableRecords
readTableRecords numTables bs =
  if BS.length bs < (numTables * tableRecord_size) then
    throw MalformedTTF
  else
    createTableRecords \buf_offset_components buf_length_components ->
      forIndices numTables \i -> do
        let bs_at_tableTag = BS.U.unsafeDrop (i * tableRecord_size) bs
            bs_at_checksum = BS.U.unsafeDrop tableTag_size bs_at_tableTag
            bs_at_offset   = BS.U.unsafeDrop checksum_size bs_at_checksum
            bs_at_length   = BS.U.unsafeDrop offset_size   bs_at_offset
            rawTableTag    = unsafeReadWord32 bs_at_tableTag
        case matchTableTag rawTableTag of
          Nothing ->
            -- Note [Unrecognized table tags]
            return ()
          Just tableTag -> do
            let tableRecord_offset = fromIntegral (unsafeReadWord32 bs_at_offset)
                tableRecord_length = fromIntegral (unsafeReadWord32 bs_at_length)
                buf_pos = fromEnum tableTag
            writePrimArray buf_offset_components buf_pos tableRecord_offset
            writePrimArray buf_length_components buf_pos tableRecord_length
  where
    tableRecord_size =
      tableTag_size +
      checksum_size +
      offset_size   +
      length_size
    tableTag_size  = 4   -- Tag
    checksum_size  = 4   -- uint32
    offset_size    = 4   -- Offset32
    length_size    = 4   -- uint32

-- Returns a slice (without copying) of the original ByteString,
-- but with offsets adjusted to the specified TTF table.
--
-- Caution: do not forget to check for NoTableRecord if the table is optional.
getTableData :: ByteString -> TableRecord -> ByteString
getTableData bs tableRecord =
  if BS.length bs < (tableRecord.offset + tableRecord.length) then
    throw MalformedTTF
  else
    BS.U.unsafeTake tableRecord.length $
    BS.U.unsafeDrop tableRecord.offset bs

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
          i = (lower + upper) `quot` 2   -- the middle of the search range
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
              idRangeIndex  = idRangeOffset `quot` 2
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

   >    idRangeIndex = idRangeOffset `quot` 2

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
      segCount   = segCountX2 `quot` 2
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

-- | The Legacy Kerning Table
data Kern =
  MkKernFormat0
    (PrimArray Int)   -- leftrightPairs  (length = nPairs, elements sorted in ascending order)
    (PrimArray Int)   -- values          (length = nPairs)
  deriving Eq

kernToList :: Kern -> [(GlyphId, GlyphId, Int)]
kernToList (MkKernFormat0 leftrightPairs values) =
  [
    (left, right, value)
      | i <- [0 .. nPairs - 1],
        let (left, right) = splitLeftRightPair (indexPrimArray leftrightPairs i)
            value = indexPrimArray values  i
  ]
  where
    nPairs = sizeofPrimArray leftrightPairs

kernFromList :: [(GlyphId, GlyphId, Int)] -> Kern
kernFromList triples =
  createKernFormat0 nPairs \buf_leftrightPairs buf_values ->
    for_ (zip [0..] triples) \(i, (left, right, value)) -> do
      let leftrightPair = mkLeftRightPair left right
      writePrimArray buf_leftrightPairs i leftrightPair
      writePrimArray buf_values i value
  where
    nPairs = length triples

instance NFData Kern where
  rnf (MkKernFormat0 a b) = rnf a `seq` rnf b

instance IsList Kern where
  type Item Kern = (GlyphId, GlyphId, Int)
  toList = kernToList
  fromList = kernFromList

instance Show Kern where
  showsPrec =
    showsUnaryWith
      (\p kern -> showsPrec p (toList kern))
      "fromList"

createKernFormat0 ::
  Int ->       -- nPairs
  ( forall s.
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    ST s ()
  ) -> Kern
createKernFormat0 nPairs cont =
  runST do
    buf_leftrightPairs <- newPrimArray nPairs
    buf_values         <- newPrimArray nPairs
    cont buf_leftrightPairs buf_values
    leftrightPairs <- unsafeFreezePrimArray buf_leftrightPairs
    values         <- unsafeFreezePrimArray buf_values
    return (MkKernFormat0 leftrightPairs values)

mkLeftRightPair :: GlyphId -> GlyphId -> Int
mkLeftRightPair left right = unsafeShiftL left 16 .|. right

splitLeftRightPair :: Int -> (GlyphId, GlyphId)
splitLeftRightPair pair = (left, right)
  where
    right = fromIntegral (fromIntegral pair :: Word16)
    left  = fromIntegral (fromIntegral (unsafeShiftR pair 16) :: Word16)

lookupKern :: Kern -> GlyphId -> GlyphId -> Maybe Int
lookupKern (MkKernFormat0 leftrightPairs values) left right =
  if left < lrMaxBound && right < lrMaxBound then
    find_kern_value 0 nPairs
  else
    Nothing
  where
    lrMaxBound = 65536   -- 2^16

    nPairs = sizeofPrimArray leftrightPairs
    pair = mkLeftRightPair left right

    -- Find the kerning value for the glyph pair.
    find_kern_value ::
      Int ->            -- lower bound for the binary search (inclusive)
      Int ->            -- upper bound for the binary search (not inclusive)
      Maybe Int
    find_kern_value lower upper =
      if lower < upper then
        case compare pair leftrightPair of
          LT -> find_kern_value lower i
          EQ -> Just value
          GT -> find_kern_value (i+1) upper
      else
        Nothing
      where
        i = (lower + upper) `quot` 2   -- the middle of the search range
        leftrightPair = indexPrimArray leftrightPairs i
        value         = indexPrimArray values i

readKern :: ByteString -> Kern
readKern bs =
  if BS.length bs < kernHeader_size then
    throw MalformedTTF
  else
    let
      bs_at_version   = bs
      bs_at_nTables   = BS.U.unsafeDrop version_size bs_at_version
      bs_at_subtables = BS.U.unsafeDrop nTables_size bs_at_nTables
      version = unsafeReadWord16 bs_at_version
      nTables = unsafeReadWord16 bs_at_nTables
    in
      if version /= 0 || nTables /= 1 then
        throw UnsupportedTTF
      else
        -- We checked that nTables==1, so we read the first (and only) subtable
        -- from the start. If support for multiple subtables is added, we will
        -- need to iterate over subtables here.
        readKernSubtable bs_at_subtables
  where
    kernHeader_size =
      version_size +
      nTables_size
    version_size    = 2   -- uint16
    nTables_size    = 2   -- uint16

readKernSubtable :: ByteString -> Kern
readKernSubtable bs =
  if BS.length bs < kernSubtableHeader_size then
    throw MalformedTTF
  else
    let
      bs_at_version  = bs
      bs_at_length   = BS.U.unsafeDrop version_size bs_at_version
      bs_at_coverage = BS.U.unsafeDrop length_size bs_at_length
      bs_at_subtable = BS.U.unsafeDrop coverage_size bs_at_coverage
      ----------------------
      coverage = unsafeReadWord16 bs_at_coverage
    in
      -- Reading the bits right-to-left:
      --   1     (1=horizontal, 0=vertical)
      --   0     (1=minimum, 0=kerning)
      --   0     (1=cross-stream, 0=normal)
      --   0     (1=override, 0=additive)
      --   0000  (reserved)
      --   00000000   format=0, a sorted list of kerning pairs and values
      if coverage /= 0b0000000000000001 then
        throw UnsupportedTTF
      else
        readKernSubtableFormat0 bs_at_subtable
  where
    kernSubtableHeader_size =
      version_size +
      length_size +
      coverage_size
    version_size      =  2   -- uint16
    length_size       =  2   -- uint16
    coverage_size     =  2   -- uint16

readKernSubtableFormat0 :: ByteString -> Kern
readKernSubtableFormat0 bs =
  if BS.length bs < kernSubtableHeader_size then
    throw MalformedTTF
  else
    let
      bs_at_nPairs    = bs
      bs_at_kernPairs = BS.U.unsafeDrop kernSubtableHeader_size bs
      nPairs = fromIntegral (unsafeReadWord16 bs_at_nPairs)
    in
      if BS.length bs_at_kernPairs < nPairs * kernPair_size then
        throw MalformedTTF
      else
        createKernFormat0 nPairs \buf_leftrightPairs buf_values ->
          forIndices nPairs \i -> do
            let bs_at_left  = BS.U.unsafeDrop (i * kernPair_size) bs_at_kernPairs
                bs_at_right = BS.U.unsafeDrop left_size  bs_at_left
                bs_at_value = BS.U.unsafeDrop right_size bs_at_right
            -------------------------
            let left  = fromIntegral (unsafeReadWord16 bs_at_left)
                right = fromIntegral (unsafeReadWord16 bs_at_right)
                value = fromIntegral (unsafeReadInt16 bs_at_value)
                leftrightPair = mkLeftRightPair left right
            writePrimArray buf_leftrightPairs i leftrightPair
            writePrimArray buf_values i value
  where
    kernSubtableHeader_size =
      nPairs_size +
      searchRange_size +
      entrySelector_size +
      rangeShift_size
    nPairs_size         = 2   -- uint16
    searchRange_size    = 2   -- uint16
    entrySelector_size  = 2   -- uint16
    rangeShift_size     = 2   -- uint16
    kernPair_size =
      left_size +
      right_size +
      value_size
    left_size           = 2   -- uint16
    right_size          = 2   -- uint16
    value_size          = 2   -- FWORD