module Codec.TTF.Reader.GPOS
  ( GPOS,
    gposKerningToList,
    lookupGPOSKerning,
    readGPOS
  ) where

import Control.DeepSeq
import Control.Exception
import Control.Monad
import Control.Monad.ST
import Data.Primitive.PrimArray
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS.U
import Data.Primitive.Array
import Data.Foldable (for_)
import Data.Maybe (maybeToList)
import GHC.IsList (IsList(..))

import Codec.TTF.Reader.Common
import Codec.TTF.Reader.CMap (GlyphId)

data GPOS =
  MkGPOS {
    coverageTables :: Array (CoverageTable CoverageTableMeta),
    pairAdjustmentTablesFormat1 :: Array PairAdjustmentTableFormat1,
    pairAdjustmentTablesFormat2 :: Array PairAdjustmentTableFormat2
  } deriving Show

gposKerningToList :: GPOS -> [(GlyphId, GlyphId, XAdvance)]
gposKerningToList gpos = do
  ctable <- toList gpos.coverageTables

  (covInd, gl1) <- coverageTableToList ctable

  (gl2, xadv) <- case ctable.meta.format of
    PairAdjustmentFormat2 -> do
      let
        paTable = indexArray gpos.pairAdjustmentTablesFormat2 ctable.meta.pairAdjustmentTableIndex
      cl1 <- maybeToList (lookupGLyphClass paTable.classDef1 gl1)
      (gl2, cl2) <- classDefToList paTable.classDef2
      pure (gl2, indexPrimArray (indexArray paTable.classToKernMap cl1) cl2)
    PairAdjustmentFormat1 -> do
      let
        paTable = indexArray gpos.pairAdjustmentTablesFormat1 ctable.meta.pairAdjustmentTableIndex
        pairSet = indexArray paTable.pairSets covInd
      pairSetToList pairSet

  pure (gl1, gl2, xadv)


coverageTableToList :: CoverageTable meta -> [(CoverageIndex, GlyphId)]
coverageTableToList MkCoverageTableFormat1{glyphArray} = zip [0 ..] (toList glyphArray)
coverageTableToList fmt2 = do

  i <- [0 .. sizeofPrimArray fmt2.startGlyphIds - 1]

  let
    startGl = indexPrimArray fmt2.startGlyphIds i
    endGl = indexPrimArray fmt2.endGlyphIds i
    startCovInd = indexPrimArray fmt2.startCoverageIndices i

  gl <- [startGl .. endGl]

  pure (startCovInd + gl - startGl, gl)


instance NFData GPOS where
  rnf (MkGPOS a b c) = rnf a `seq` rnf b `seq` rnf c

type CoverageIndex = Int

data CoverageTable a =
  MkCoverageTableFormat1 {
    meta :: a,
    glyphArray :: PrimArray GlyphId -- ordered
  } |
  MkCoverageTableFormat2 {
    meta :: a,
    startGlyphIds :: PrimArray GlyphId, -- ordered
    endGlyphIds :: PrimArray GlyphId,
    startCoverageIndices :: PrimArray CoverageIndex
  } deriving Show


instance NFData a => NFData (CoverageTable a) where
  rnf (MkCoverageTableFormat1 a b) = rnf a `seq` rnf b
  rnf (MkCoverageTableFormat2 a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

distEither :: CoverageTable (Either a b) -> Either (CoverageTable a) (CoverageTable b)
distEither ct
  | Left a <- ct.meta = Left ct{ meta = a }
  | Right b <- ct.meta = Right ct{ meta = b }

data CoverageTableMeta =
  MkCoverageTableMeta {
    format :: {-# UNPACK #-} PairAdjustmentFormat,
    pairAdjustmentTableIndex :: Int
  } deriving Show

data KerningPairsRef =
  MkKerningPairsRef {
    pairSetIndex :: CoverageIndex,
    coverageTableMeta :: CoverageTableMeta
  }

instance NFData CoverageTableMeta where
  rnf (MkCoverageTableMeta a b) = rnf a `seq` rnf b

data PairAdjustmentFormat = PairAdjustmentFormat1 | PairAdjustmentFormat2
  deriving Show

instance NFData PairAdjustmentFormat where
  rnf PairAdjustmentFormat1 = ()
  rnf PairAdjustmentFormat2 = ()

data PairAdjustmentTableFormat1 =
  MkPairAdjustmentTableFormat1 {
    pairSets :: Array PairSet -- ordered, the same index as in coverage table
  } deriving Show


instance NFData PairAdjustmentTableFormat1 where
  rnf (MkPairAdjustmentTableFormat1 p) = rnf p


data PairSet =
  MkPairSet {
    secondGlyphs :: PrimArray GlyphId,
    valueRecords1 :: PrimArray XAdvance
  } deriving Show

pairSetToList :: PairSet -> [(GlyphId, XAdvance)]
pairSetToList ps = do
  i <- [ 0 .. sizeofPrimArray ps.secondGlyphs - 1]
  pure (indexPrimArray ps.secondGlyphs i, indexPrimArray ps.valueRecords1 i)

instance NFData PairSet where
  rnf (MkPairSet a b) = rnf a `seq` rnf b

type XAdvance = Int

data PairAdjustmentTableFormat2 =
  MkPairAdjustmentTableFormat2 {
    classDef1 :: ClassDef,
    classDef2 :: ClassDef,
    classToKernMap :: Array (PrimArray XAdvance)
  } deriving Show

instance NFData PairAdjustmentTableFormat2 where
  rnf (MkPairAdjustmentTableFormat2 a b c) = rnf a `seq` rnf b `seq` rnf c

data ClassDef =
  ClassDefFormat1 {
    startGlyphID :: GlyphId,
    classValueArray :: PrimArray ClassId
  } |
  ClassDefFormat2 {
    startGlyphIds :: PrimArray GlyphId, -- ordered
    endGlyphIds :: PrimArray GlyphId,
    classes :: PrimArray ClassId
  } deriving Show

type ClassId = Int


instance NFData ClassDef where
  rnf (ClassDefFormat1 a b) = rnf a `seq` rnf b
  rnf (ClassDefFormat2 a b c) = rnf a `seq` rnf b `seq` rnf c

classDefToList :: ClassDef -> [(GlyphId, ClassId)]
classDefToList ClassDefFormat1 {
    startGlyphID,
    classValueArray
  } = do
  i <- [0 .. sizeofPrimArray classValueArray - 1]
  pure (startGlyphID + i, indexPrimArray classValueArray i)

classDefToList fmt2 = do
  i <- [0 .. sizeofPrimArray fmt2.startGlyphIds - 1]

  let
    startGl = indexPrimArray fmt2.startGlyphIds i
    endGl = indexPrimArray fmt2.endGlyphIds i
    startCovInd = indexPrimArray fmt2.classes i

  gl <- [startGl .. endGl]

  pure (gl, startCovInd)

binary_search :: PrimArray GlyphId -> GlyphId -> Maybe Int
binary_search arr ref = go Nothing 0 (sizeofPrimArray arr) where
  go ::
    Maybe Int ->
    Int ->            -- lower bound for the binary search (inclusive)
    Int ->            -- upper bound for the binary search (not inclusive)
    Maybe Int
  go def lower upper =
    if lower < upper then
        case compare ref val of
          LT -> go (Just i) lower i
          EQ -> Just i
          GT -> go def (i+1) upper
      else
        def
      where
        i = (lower + upper) `div` 2   -- the middle of the search range
        val = indexPrimArray arr i

rangeBinarySearch :: PrimArray GlyphId -> PrimArray GlyphId -> GlyphId -> Maybe Int
rangeBinarySearch lower upper ref = case binary_search upper ref of
  Just i | let a = indexPrimArray lower i
         , LT /= compare ref a -> Just i
  _ -> Nothing

strictBinarySearch :: PrimArray GlyphId -> GlyphId -> Maybe Int
strictBinarySearch arr ref = case binary_search arr ref of
  Just i | let a = indexPrimArray arr i
         , EQ == compare ref a -> Just i
  _ -> Nothing

lookupGPOSKerningPairsRef :: GPOS -> GlyphId -> Maybe KerningPairsRef
lookupGPOSKerningPairsRef MkGPOS{coverageTables} gl =
  case for_ coverageTables findGlyphInCoverageTable of
    Left res -> Just res
    Right{} -> Nothing
  where
    findGlyphInCoverageTable MkCoverageTableFormat1{meta, glyphArray} =
      case strictBinarySearch glyphArray gl of
        Just i -> Left MkKerningPairsRef{pairSetIndex = i, coverageTableMeta = meta}
        Nothing -> pure ()
    findGlyphInCoverageTable MkCoverageTableFormat2{meta, startGlyphIds, endGlyphIds, startCoverageIndices} =
      case rangeBinarySearch startGlyphIds endGlyphIds gl of
        Just i ->
          let
            startGl = indexPrimArray startGlyphIds i
            startCoverageIndex = indexPrimArray startCoverageIndices i
          in Left MkKerningPairsRef{pairSetIndex = startCoverageIndex + (gl - startGl), coverageTableMeta = meta}
        Nothing -> pure ()

lookupGLyphClass :: ClassDef -> GlyphId -> Maybe ClassId
lookupGLyphClass classDef glyph = case classDef of
  ClassDefFormat1{startGlyphID,classValueArray} ->
    if i >= 0 && sizeofPrimArray classValueArray > i then
      Just (indexPrimArray classValueArray i)
    else Nothing
    where
      i = glyph - startGlyphID
  ClassDefFormat2 {
    startGlyphIds,
    endGlyphIds,
    classes
  } -> indexPrimArray classes <$> rangeBinarySearch startGlyphIds endGlyphIds glyph

lookupGPOSKerning :: GPOS -> GlyphId -> GlyphId -> Maybe Int -- Includes horizontal adjustment for advance
lookupGPOSKerning gpos@MkGPOS{pairAdjustmentTablesFormat1, pairAdjustmentTablesFormat2} glyph1 glyph2 =
  lookupSecondGlyph =<< lookupGPOSKerningPairsRef gpos glyph1
  where
    lookupSecondGlyph MkKerningPairsRef {pairSetIndex, coverageTableMeta}
      | MkCoverageTableMeta PairAdjustmentFormat1 i <- coverageTableMeta =
        let
          MkPairAdjustmentTableFormat1{pairSets} = indexArray pairAdjustmentTablesFormat1 i
        in
          if length pairSets < pairSetIndex || pairSetIndex < 0 then
            throw MalformedTTF
          else
        let
          MkPairSet{secondGlyphs, valueRecords1} = indexArray pairSets pairSetIndex
          m_glyph2Index = strictBinarySearch secondGlyphs glyph2
        in fmap (indexPrimArray valueRecords1) m_glyph2Index

    lookupSecondGlyph MkKerningPairsRef{coverageTableMeta}
      | MkCoverageTableMeta PairAdjustmentFormat2 i <- coverageTableMeta = do
        let paTable = indexArray pairAdjustmentTablesFormat2 i
        class1 <- lookupGLyphClass paTable.classDef1 glyph1
        class2 <- lookupGLyphClass paTable.classDef2 glyph2

        guard (class1 >= 0 && length paTable.classToKernMap > class1)

        let class2ToKernMap = indexArray paTable.classToKernMap class1

        guard (class2 >= 0 && sizeofPrimArray class2ToKernMap > class2)

        pure (indexPrimArray class2ToKernMap class2)

readGPOS :: ByteString -> GPOS
readGPOS bs = if BS.length bs < gposHeader_size then
    throw MalformedTTF
  else
    let -- BS.U.unsafeDrop
      bs_at_majorVersion      = bs
      bs_at_minorVersion      = BS.U.unsafeDrop majorVersion_size bs_at_majorVersion
      bs_at_scriptListOffset  = BS.U.unsafeDrop minorVersion_size bs_at_minorVersion
      bs_at_featureListOffset = BS.U.unsafeDrop scriptListOffset_size bs_at_scriptListOffset
      bs_at_lookupListOffset  = BS.U.unsafeDrop featureListOffset_size bs_at_featureListOffset
      ----------------------------------------------------------------------------------------
      majorVersion      = unsafeReadWord16 bs_at_majorVersion
      minorVersion      = unsafeReadWord16 bs_at_minorVersion
      -- scriptListOffset  = fromIntegral (unsafeReadWord16 bs_at_scriptListOffset)
      -- We decided that we don't care about scripts tables, because
      -- almost all the fonts from the test data just fill all the features
      -- into array of featureIndices for each language system in the font
      featureListOffset = fromIntegral (unsafeReadWord16 bs_at_featureListOffset)
      lookupListOffset  = fromIntegral (unsafeReadWord16 bs_at_lookupListOffset)
    in
      if majorVersion /= 1 || minorVersion /= 0 then
        throw UnsupportedTTF
      else
        let kernIndices = kernIndicesInFeatureList (BS.U.unsafeDrop featureListOffset bs)
        in readGPOSTableAtIndices kernIndices (BS.U.unsafeDrop lookupListOffset bs)
  where
    gposHeader_size =
      majorVersion_size +
      minorVersion_size +
      scriptListOffset_size +
      featureListOffset_size +
      lookupListOffset_size

    majorVersion_size = 2 -- uint16
    minorVersion_size = 2 -- uint16
    scriptListOffset_size = 2 -- Offset16
    featureListOffset_size = 2 -- Offset16
    lookupListOffset_size = 2 -- Offset16

readGPOSTableAtIndices :: [Int] -> ByteString -> GPOS
readGPOSTableAtIndices indices bs =
  if BS.length bs < lookupCount_size then
    throw MalformedTTF
  else
    let
      bs_at_lookupCount = bs
      bs_at_lookupOffsets = BS.U.unsafeDrop lookupCount_size bs_at_lookupCount
      ------------------------------------------------------------------------
      lookupCount = fromIntegral (unsafeReadWord16 bs_at_lookupCount)
    in
      if BS.length bs_at_lookupOffsets < lookupCount * lookupOffset_size then
        throw MalformedTTF
      else collectGPOS do
        i <- indices
        unless (i < lookupCount && i >= 0) do
          throw MalformedTTF
        let
          bs_at_lookupOffset = BS.U.unsafeDrop (i * lookupOffset_size) bs_at_lookupOffsets
          --------------------------------------------------------------------------------
          lookupOffset = fromIntegral (unsafeReadWord16 bs_at_lookupOffset)

        when (BS.length bs_at_lookupCount < lookupOffset + lookupHeader_size) do
          throw MalformedTTF

        let
          bs_at_lookupType = BS.U.unsafeDrop lookupOffset bs
          bs_at_subTableCount = BS.U.unsafeDrop (lookupType_size + lookupFlag_size) bs_at_lookupType
          bs_at_subTableOffsets =  BS.U.unsafeDrop subTableCount_size bs_at_subTableCount
          -------------------------------------------------------------------------------
          lookupType = unsafeReadWord16 bs_at_lookupType
          subTableCount = fromIntegral (unsafeReadWord16 bs_at_subTableCount)

        guard (lookupType == 2) -- Pair Adjustment

        when (BS.length bs_at_subTableOffsets < subTableCount * subTableOffset_size) do
          throw MalformedTTF

        j <- [0 .. subTableCount - 1]
        let
          bs_at_subTableOffset = BS.U.unsafeDrop (j * subTableOffset_size) bs_at_subTableOffsets
          --------------------------------------------------------------------------------------
          subTableOffset = fromIntegral (unsafeReadWord16 bs_at_subTableOffset)

        when (BS.length bs_at_lookupType < subTableOffset) do
          throw MalformedTTF

        let
          bs_at_posFormat = BS.U.unsafeDrop subTableOffset bs_at_lookupType

        pure (readPairPosTable bs_at_posFormat)

  where

    lookupCount_size = 2 -- uint16
    lookupOffset_size = 2 -- Offset16

    lookupHeader_size =
      lookupType_size +
      lookupFlag_size +
      subTableCount_size

    lookupType_size = 2 -- uint16
    lookupFlag_size = 2 -- uint16
    subTableCount_size = 2 -- uint16
    subTableOffset_size = 2 -- Offset16

readPairPosTable ::
  ByteString ->
  Either (CoverageTable PairAdjustmentTableFormat1) (CoverageTable PairAdjustmentTableFormat2)
readPairPosTable bs =
  if BS.length bs < pairAdjustmentTableHeader_size then
    throw MalformedTTF
  else
  let
    bs_at_posFormat = bs
    bs_at_coverageOffset = BS.U.unsafeDrop posFormat_size bs_at_posFormat
    bs_at_valueFormat1 = BS.U.unsafeDrop coverageOffset_size bs_at_coverageOffset
    bs_at_valueFormat2 = BS.U.unsafeDrop valueFormat1_size bs_at_valueFormat1
    bs_at_formatSpecificPart = BS.U.unsafeDrop valueFormat2_size bs_at_valueFormat2
    -------------------------------------------------------------------------------
    posFormat = unsafeReadWord16 bs_at_posFormat
    coverageOffset = fromIntegral (unsafeReadWord16 bs_at_coverageOffset)
    valueFormat1 = unsafeReadWord16 bs_at_valueFormat1
    valueFormat2 = unsafeReadWord16 bs_at_valueFormat2
  in
    if not (valueFormat1 == 4 && valueFormat2 == 0) then
      throw UnsupportedTTF
    else
  let
    pairAdjustment = case posFormat of
      1 -> Left (parsePairPosTableFormat1 bs_at_posFormat bs_at_formatSpecificPart)
      2 -> Right (parsePairPosTableFormat2 bs_at_posFormat bs_at_formatSpecificPart)
      _ -> throw MalformedTTF
  in
    if (BS.length bs_at_posFormat < coverageOffset) then
      throw MalformedTTF
    else
  let
    bs_at_coverageFormat = BS.U.unsafeDrop coverageOffset bs_at_posFormat
    ---------------------------------------------------------------------
    coverageTable = readCoverageTable pairAdjustment bs_at_coverageFormat
  in distEither coverageTable
  where
    pairAdjustmentTableHeader_size =
      posFormat_size +
      coverageOffset_size +
      valueFormat1_size +
      valueFormat2_size

    posFormat_size = 2 -- uint16
    coverageOffset_size = 2 -- Offset16
    valueFormat1_size = 2 -- uint16
    valueFormat2_size = 2 -- uint16

parsePairPosTableFormat1 :: ByteString -> ByteString -> PairAdjustmentTableFormat1
parsePairPosTableFormat1 bs_at_posFormat bs_at_pairSetCount =
  if BS.length bs_at_pairSetCount < pairSetCount_size then
    throw MalformedTTF
  else
    let
      bs_at_pairSetOffsets = BS.U.unsafeDrop pairSetCount_size bs_at_pairSetCount
      ---------------------------------------------------------------------------
      pairSetCount = fromIntegral (unsafeReadWord16 bs_at_pairSetCount)
    in
      if BS.length bs_at_pairSetOffsets < pairSetOffset_size * pairSetCount then
        throw MalformedTTF
      else
    createPairAdjustmentTableFormat1 pairSetCount \buf_pairSets ->
      forIndices pairSetCount \i -> do
        let
          bs_at_pairSetOffset = BS.U.unsafeDrop (i * pairSetOffset_size) bs_at_pairSetOffsets
          -----------------------------------------------------------------------------------
          pairSetOffset = fromIntegral (unsafeReadWord16 bs_at_pairSetOffset)

        when (BS.length bs_at_posFormat < pairSetOffset + pairValueCount_size) do
          throw MalformedTTF

        let
          bs_at_pairValueCount = BS.U.unsafeDrop pairSetOffset bs_at_posFormat
          bs_at_pairValueRecords = BS.U.unsafeDrop pairValueCount_size bs_at_pairValueCount
          ---------------------------------------------------------------------------------
          pairValueCount = fromIntegral (unsafeReadWord16 bs_at_pairValueCount)
        when (BS.length bs_at_pairValueRecords < pairValueCount * pairValueRecord_size) do
          throw MalformedTTF

        let
          pairSet = createPairSet pairValueCount \buf_secondGlyphs buf_valueRecords1 ->
            forIndices pairValueCount \j -> do
              let
                bs_at_secondGlyph = BS.U.unsafeDrop (j * pairValueRecord_size) bs_at_pairValueRecords
                bs_at_valueRecord1 = BS.U.unsafeDrop secondGlyph_size bs_at_secondGlyph
                -----------------------------------------------------------------------
                secondGlyph = fromIntegral (unsafeReadWord16 bs_at_secondGlyph)
                valueRecord1 = fromIntegral (unsafeReadInt16 bs_at_valueRecord1)
              writePrimArray buf_secondGlyphs j secondGlyph
              writePrimArray buf_valueRecords1 j valueRecord1

        writeArray buf_pairSets i $! pairSet
  where
    pairSetCount_size = 2 -- uint16
    pairSetOffset_size = 2 -- Offset16

    pairValueCount_size = 2 -- uint16

    pairValueRecord_size =
      secondGlyph_size +
      valueRecord1_size

    secondGlyph_size = 2 -- uint16
    valueRecord1_size = 2 -- int16
    -- there is no valueRecord2_size because valueFormat2 == 0, checked in readPairPosTable

createPairAdjustmentTableFormat1 ::
  Int ->
  (forall s. MutableArray s PairSet -> ST s ()) -> PairAdjustmentTableFormat1
createPairAdjustmentTableFormat1 size cont =
  runST do
    buf_pairSets <- newArray size (error "createPairAdjustmentTableFormat1: impossible happened!")
    cont buf_pairSets
    pairSets <- unsafeFreezeArray buf_pairSets
    pure MkPairAdjustmentTableFormat1{pairSets}

createPairSet :: Int -> (forall s . MutablePrimArray s GlyphId -> MutablePrimArray s XAdvance -> ST s ()) -> PairSet
createPairSet size cont =
  runST do
    buf_secondGlyphs <- newPrimArray size
    buf_valueRecords1 <- newPrimArray size
    cont buf_secondGlyphs buf_valueRecords1
    secondGlyphs <- unsafeFreezePrimArray buf_secondGlyphs
    valueRecords1 <- unsafeFreezePrimArray buf_valueRecords1
    pure MkPairSet{secondGlyphs, valueRecords1}

parsePairPosTableFormat2 :: ByteString -> ByteString -> PairAdjustmentTableFormat2
parsePairPosTableFormat2 bs_at_posFormat bs_at_classDef1Offset =
  if BS.length bs_at_classDef1Offset < pairAdjustmentFormatSpecific_size then
    throw MalformedTTF
  else
    let
      bs_at_classDef2Offset = BS.U.unsafeDrop classDef1Offset_size bs_at_classDef1Offset
      bs_at_class1Count = BS.U.unsafeDrop classDef2Offset_size bs_at_classDef2Offset
      bs_at_class2Count = BS.U.unsafeDrop class1Count_size bs_at_class1Count
      bs_at_class1Records = BS.U.unsafeDrop class2Count_size bs_at_class2Count
      ------------------------------------------------------------------------
      classDef1Offset = fromIntegral (unsafeReadWord16 bs_at_classDef1Offset)
      classDef2Offset = fromIntegral (unsafeReadWord16 bs_at_classDef2Offset)
      class1Count = fromIntegral (unsafeReadWord16 bs_at_class1Count)
      class2Count = fromIntegral (unsafeReadWord16 bs_at_class2Count)
    in
    if BS.length bs_at_posFormat < classDef1Offset || BS.length bs_at_posFormat < classDef2Offset then
      throw MalformedTTF
    else
    let
      bs_at_classDef1 = BS.U.unsafeDrop classDef1Offset bs_at_posFormat
      bs_at_classDef2 = BS.U.unsafeDrop classDef2Offset bs_at_posFormat
      -----------------------------------------------------------------
      classDef1 = readClassDef bs_at_classDef1
      classDef2 = readClassDef bs_at_classDef2
    in
    if BS.length bs_at_class1Records < (class1Count * class2Count * class2Record_size) then
      throw MalformedTTF
    else
    let
      classToKernMap = createClassToKernMap class1Count class2Count \i j ->
        let bs_at_class2Record = BS.U.unsafeDrop (i * j * class2Record_size) bs_at_class1Records
        in fromIntegral (unsafeReadInt16 bs_at_class2Record)
    in
      MkPairAdjustmentTableFormat2{classDef1, classDef2, classToKernMap}
  where
    pairAdjustmentFormatSpecific_size =
      classDef1Offset_size +
      classDef2Offset_size +
      class1Count_size +
      class2Count_size

    classDef1Offset_size = 2 -- Offset16
    classDef2Offset_size = 2 -- Offset16
    class1Count_size = 2 -- uint16
    class2Count_size = 2 -- uint16

    class2Record_size = valueRecord1_size

    valueRecord1_size = 2 -- int16
    -- there is no valueRecord2_size because valueFormat2 == 0, checked in readPairPosTable

createClassToKernMap :: Int -> Int -> (Int -> Int -> XAdvance) -> Array (PrimArray XAdvance)
createClassToKernMap x y cont =
  runST do
    buf_class1Records <- newArray x mempty

    forIndices x \i -> do
      buf_class2Records <- newPrimArray y

      forIndices y \j ->
        writePrimArray buf_class2Records j (cont i j)

      class2Records <- unsafeFreezePrimArray buf_class2Records
      writeArray buf_class1Records i class2Records

    unsafeFreezeArray buf_class1Records

readClassDef :: ByteString -> ClassDef
readClassDef bs =
  if BS.length bs < classFormat_size then
    throw MalformedTTF
  else case unsafeReadWord16 bs of
      1 -> readClassTableFormat1
      2 -> readClassTableFormat2
      _illegal_coverage_format -> throw MalformedTTF
  where
    classFormat_size = 2 -- uint16

    format1Header_size =
      startGlyphID_size +
      glyphCount_size

    startGlyphID_size = 2 -- uint16
    glyphCount_size = 2 -- uint16
    classValue_size = 2 -- uint16

    readClassTableFormat1 =
      let
        bs_at_startGlyphID = BS.U.unsafeDrop classFormat_size bs
      in
      if BS.length bs_at_startGlyphID < format1Header_size then
        throw MalformedTTF
      else
      let
        bs_at_glyphCount = BS.U.unsafeDrop startGlyphID_size bs_at_startGlyphID
        bs_at_classValueArray = BS.U.unsafeDrop glyphCount_size bs_at_glyphCount
        ------------------------------------------------------------------------
        startGlyphID = fromIntegral (unsafeReadWord16 bs_at_startGlyphID)
        glyphCount = fromIntegral (unsafeReadWord16 bs_at_glyphCount)
      in
      if BS.length bs_at_classValueArray < (glyphCount * classValue_size) then
        throw MalformedTTF
      else
        let
          classValueArray = generatePrimArray glyphCount \i ->
            let
              bs_at_classValue = BS.U.unsafeDrop (i * classValue_size) bs_at_classValueArray
            in fromIntegral (unsafeReadWord16 bs_at_classValue)
        in ClassDefFormat1{startGlyphID, classValueArray}

    classRangeCount_size = 2 -- uint16

    classRangeRecord_size =
      startGlyphID_size +
      endGlyphID_size +
      class_size

    endGlyphID_size = 2 -- uint16
    class_size = 2 -- uint16

    readClassTableFormat2 =
      let
        bs_at_classRangeCount = BS.U.unsafeDrop classFormat_size bs
      in
      if BS.length bs_at_classRangeCount < classRangeCount_size then
        throw MalformedTTF
      else
      let
        bs_at_classRangeRecords = BS.U.unsafeDrop classRangeCount_size bs_at_classRangeCount
        ------------------------------------------------------------------------------------
        classRangeCount = fromIntegral (unsafeReadWord16 bs_at_classRangeCount)
      in
      if BS.length bs_at_classRangeRecords < (classRangeCount * classRangeRecord_size) then
        throw MalformedTTF
      else
      createClassDefFormat2 classRangeCount \buf_startGlyphIds buf_endGlyphIds buf_classes ->
        forIndices classRangeCount \i -> do
          let
            bs_at_startGlyphID = BS.U.unsafeDrop (i * classRangeRecord_size) bs_at_classRangeRecords
            bs_at_endGlyphID = BS.U.unsafeDrop startGlyphID_size bs_at_startGlyphID
            bs_at_class = BS.U.unsafeDrop endGlyphID_size bs_at_endGlyphID
            --------------------------------------------------------------
            startGlyphID = fromIntegral (unsafeReadWord16 bs_at_startGlyphID)
            endGlyphID = fromIntegral (unsafeReadWord16 bs_at_endGlyphID)
            class_ = fromIntegral (unsafeReadWord16 bs_at_class)

          writePrimArray buf_startGlyphIds i startGlyphID
          writePrimArray buf_endGlyphIds i endGlyphID
          writePrimArray buf_classes i class_

createClassDefFormat2 ::
  Int ->
  ( forall s.
    MutablePrimArray s GlyphId ->
    MutablePrimArray s GlyphId ->
    MutablePrimArray s ClassId ->
    ST s ()
  ) -> ClassDef
createClassDefFormat2 size cont =
  runST do
    buf_startGlyphIds <- newPrimArray size
    buf_endGlyphIds <- newPrimArray size
    buf_classes <- newPrimArray size

    cont buf_startGlyphIds buf_endGlyphIds buf_classes

    startGlyphIds <- unsafeFreezePrimArray buf_startGlyphIds
    endGlyphIds <- unsafeFreezePrimArray buf_endGlyphIds
    classes <- unsafeFreezePrimArray buf_classes

    pure ClassDefFormat2{startGlyphIds, endGlyphIds, classes}

readCoverageTable :: m -> ByteString -> CoverageTable m
readCoverageTable meta bs =
  if BS.length bs < coverageFormat_size then
    throw MalformedTTF
  else case unsafeReadWord16 bs of
      1 -> readCoverageTableFormat1
      2 -> readCoverageTableFormat2
      _illegal_coverage_format -> throw MalformedTTF
  where
    coverageFormat_size = 2 -- uint16
    glyphCount_size = 2 -- uint16
    glyph_size = 2 -- uint16

    readCoverageTableFormat1 =
      let
        bs_at_glyphCount = BS.U.unsafeDrop coverageFormat_size bs
        bs_at_glyphs = BS.U.unsafeDrop glyphCount_size bs_at_glyphCount
      in
        if BS.length bs_at_glyphCount < glyphCount_size then
          throw MalformedTTF
        else
          let glyphCount = fromIntegral (unsafeReadWord16 bs_at_glyphCount)
          in
            if BS.length bs_at_glyphs < glyphCount * glyph_size then
              throw MalformedTTF
            else
            let
              glyphArray = generatePrimArray glyphCount \i ->
                let
                  bs_at_glyph = BS.U.unsafeDrop (i * glyph_size) bs_at_glyphs
                in fromIntegral (unsafeReadWord16 bs_at_glyph)
            in MkCoverageTableFormat1{meta, glyphArray}

    rangeCount_size = 2 -- uint16

    rangeRecord_size =
      startGlyphID_size +
      endGlyphID_size +
      startCoverageIndex_size

    startGlyphID_size = 2 -- uint16
    endGlyphID_size = 2 -- uint16
    startCoverageIndex_size = 2 -- uint16

    readCoverageTableFormat2 =
      let
        bs_at_rangeCount = BS.U.unsafeDrop coverageFormat_size bs
        bs_at_rangeRecords = BS.U.unsafeDrop rangeCount_size bs_at_rangeCount
      in
        if BS.length bs_at_rangeCount < rangeCount_size then
          throw MalformedTTF
        else
          let rangeCount = fromIntegral (unsafeReadWord16 bs_at_rangeCount)
          in
            if BS.length bs_at_rangeRecords < rangeCount * rangeRecord_size then
              throw MalformedTTF
            else createCoverageTableFormat2 meta rangeCount
              \ buf_startGlyphIds
                buf_endGlyphIds
                buf_startCoverageIndices ->
              forIndices rangeCount \i -> do
                let
                  bs_at_startGlyphId = BS.U.unsafeDrop (i * rangeRecord_size) bs_at_rangeRecords
                  bs_at_endGlyphId = BS.U.unsafeDrop startGlyphID_size bs_at_startGlyphId
                  bs_at_startCoverageIndex = BS.U.unsafeDrop endGlyphID_size bs_at_endGlyphId
                  ---------------------------------------------------------------------------
                  startGlyphId = fromIntegral (unsafeReadWord16 bs_at_startGlyphId)
                  endGlyphId = fromIntegral (unsafeReadWord16 bs_at_endGlyphId)
                  startCoverageIndex = fromIntegral (unsafeReadWord16 bs_at_startCoverageIndex)

                writePrimArray buf_startGlyphIds i startGlyphId
                writePrimArray buf_endGlyphIds i endGlyphId
                writePrimArray buf_startCoverageIndices i startCoverageIndex

createCoverageTableFormat2 ::
  m ->
  Int ->
  ( forall s.
    MutablePrimArray s GlyphId ->
    MutablePrimArray s GlyphId ->
    MutablePrimArray s CoverageIndex ->
    ST s ()
  ) -> CoverageTable m
createCoverageTableFormat2 meta rangeCount cont =
  runST do
    buf_startGlyphIds <- newPrimArray rangeCount
    buf_endGlyphIds <- newPrimArray rangeCount
    buf_startCoverageIndices <- newPrimArray rangeCount

    cont buf_startGlyphIds buf_endGlyphIds buf_startCoverageIndices

    startGlyphIds <- unsafeFreezePrimArray buf_startGlyphIds
    endGlyphIds <- unsafeFreezePrimArray buf_endGlyphIds
    startCoverageIndices <- unsafeFreezePrimArray buf_startCoverageIndices

    pure MkCoverageTableFormat2{meta, startGlyphIds, endGlyphIds, startCoverageIndices}

collectGPOS :: [Either (CoverageTable PairAdjustmentTableFormat1) (CoverageTable PairAdjustmentTableFormat2)] -> GPOS
collectGPOS = go 0 [] 0 [] where
  go fmt1count fmt1ct fmt2count fmt2ct (Left fmt1pa : xs) =
      go fmt1count' fmt1ct' fmt2count fmt2ct xs where
        fmt1count' = fmt1count + 1
        n = fmt1count + fmt2count
        fmt1ct' = ( n , fmt1pa) : fmt1ct

  go fmt1count fmt1ct fmt2count fmt2ct (Right fmt2pa : xs) =
      go fmt1count fmt1ct fmt2count' fmt2ct' xs where
        fmt2count' = fmt2count + 1
        n = fmt1count + fmt2count
        fmt2ct' = (n , fmt2pa) : fmt2ct

  go fmt1count fmt1ct fmt2count fmt2ct [] = createGPOSTable fmt1count fmt2count
    \ buf_coverageTables
      buf_pairAdjustmentTablesFormat1
      buf_pairAdjustmentTablesFormat2 -> do
        for_ (zip [0 .. ] fmt1ct) \(i, (j, ct)) -> do
          writeArray buf_pairAdjustmentTablesFormat1 i $! ct.meta
          let meta' = MkCoverageTableMeta PairAdjustmentFormat1 i
          writeArray buf_coverageTables j $! ct {meta = meta'}

        for_ (zip [0 .. ] fmt2ct) \(i, (j, ct)) -> do
          writeArray buf_pairAdjustmentTablesFormat2 i $! ct.meta
          let meta' = MkCoverageTableMeta PairAdjustmentFormat2 i
          writeArray buf_coverageTables j $! ct {meta = meta'}

createGPOSTable ::
  Int ->
  Int ->
  ( forall s.
    MutableArray s (CoverageTable CoverageTableMeta) ->
    MutableArray s PairAdjustmentTableFormat1 ->
    MutableArray s PairAdjustmentTableFormat2 ->
    ST s ()
  ) -> GPOS
createGPOSTable fmt1count fmt2count cont =
  runST do
    buf_coverageTables <- newArray (fmt1count + fmt2count) (error "createGPOSTable: impossible happened!")
    buf_pairAdjustmentTablesFormat1 <- newArray fmt1count (error "createGPOSTable: impossible happened!")
    buf_pairAdjustmentTablesFormat2 <- newArray fmt2count (error "createGPOSTable: impossible happened!")

    cont buf_coverageTables buf_pairAdjustmentTablesFormat1 buf_pairAdjustmentTablesFormat2

    coverageTables <- unsafeFreezeArray buf_coverageTables
    pairAdjustmentTablesFormat1 <- unsafeFreezeArray buf_pairAdjustmentTablesFormat1
    pairAdjustmentTablesFormat2 <- unsafeFreezeArray buf_pairAdjustmentTablesFormat2

    pure MkGPOS{coverageTables, pairAdjustmentTablesFormat1, pairAdjustmentTablesFormat2}

kernIndicesInFeatureList :: ByteString -> [Int]
kernIndicesInFeatureList bs =
  if BS.length bs < featureCount_size then
    throw MalformedTTF
    else
      let
        bs_at_featureCount = bs
        bs_at_featureRecords = BS.U.unsafeDrop featureCount_size bs_at_featureCount
        ---------------------------------------------------------------------------
        featureCount = fromIntegral (unsafeReadWord16 bs_at_featureCount)
      in if BS.length bs < featureRecord_size * featureCount then
        throw MalformedTTF
      else do
        i <- [0 .. featureCount - 1]
        let
          bs_at_featureTag = BS.U.unsafeDrop (i * featureRecord_size) bs_at_featureRecords
          bs_at_featureOffset = BS.U.unsafeDrop featureTag_size bs_at_featureTag
          ----------------------------------------------------------------------
          featureTag = unsafeReadWord32 bs_at_featureTag
          featureOffset = fromIntegral (unsafeReadWord16 bs_at_featureOffset)

        guard (featureTag == kernTag)

        when (BS.length bs < featureOffset + feature_size) do
          throw MalformedTTF

        let
          bs_at_featureParamsOffset = BS.U.unsafeDrop featureOffset bs
          bs_at_lookupIndexCount = BS.U.unsafeDrop featureParamsOffset_size bs_at_featureParamsOffset
          bs_at_lookupListIndices = BS.U.unsafeDrop lookupIndexCount_size bs_at_lookupIndexCount
          --------------------------------------------------------------------------------------
          featureParamsOffset = unsafeReadWord16 bs_at_featureParamsOffset
          lookupIndexCount = fromIntegral (unsafeReadWord16 bs_at_lookupIndexCount)

        when (featureParamsOffset /= 0) do
          throw UnsupportedTTF

        when (BS.length bs_at_lookupListIndices < lookupIndexCount * lookupIndex_size) do
          throw MalformedTTF

        j <- [0 .. lookupIndexCount - 1]

        let
          bs_at_lookupIndex = BS.U.unsafeDrop (j * lookupIndex_size) bs_at_lookupListIndices
          ----------------------------------------------------------------------------------
          lookupIndex = fromIntegral (unsafeReadWord16 bs_at_lookupIndex)

        pure lookupIndex
  where
    featureRecord_size =
      featureTag_size +
      featureOffset_size

    featureCount_size = 2 -- uint16
    featureTag_size = 4 -- Tag
    featureOffset_size = 2 -- Offset16

    kernTag = 0x6b65726e -- "kern"

    feature_size =
      featureParamsOffset_size +
      lookupIndexCount_size

    featureParamsOffset_size = 2 -- Offset16
    lookupIndexCount_size = 2 -- uint16
    lookupIndex_size = 2 -- uint16
