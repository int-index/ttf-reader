module Codec.TTF.Reader.GPOS
  ( GPOS,
    gposKerningToList,
    lookupGPOSKerning,
    readGPOS,

    GPOS_Lookup(..),
    GPOS_FeatureRecord(..),
    GPOS_DebugView(..),
    readGPOS_DebugView,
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
import Data.Containers.ListUtils (nubOrd)

import Codec.TTF.Reader.Common
import Codec.TTF.Reader.CMap (GlyphId)
import qualified Codec.TTF.Reader.Schema.GPOS as S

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
      cl1 <- maybeToList (lookupGlyphClass paTable.classDef1 gl1)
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
distEither ct =
  case ct.meta of
    Left  a -> Left  ct{ meta = a }
    Right b -> Right ct{ meta = b }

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
    xAdvances :: PrimArray XAdvance
  } deriving Show

pairSetToList :: PairSet -> [(GlyphId, XAdvance)]
pairSetToList ps = do
  i <- [ 0 .. sizeofPrimArray ps.secondGlyphs - 1]
  pure (indexPrimArray ps.secondGlyphs i, indexPrimArray ps.xAdvances i)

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

lookupGlyphClass :: ClassDef -> GlyphId -> Maybe ClassId
lookupGlyphClass classDef glyph = case classDef of
  ClassDefFormat1{startGlyphID,classValueArray} -> do
    let i = glyph - startGlyphID
    guard (i >= 0 && sizeofPrimArray classValueArray > i)
    Just (indexPrimArray classValueArray i)
  ClassDefFormat2 {
    startGlyphIds,
    endGlyphIds,
    classes
  } -> indexPrimArray classes <$> rangeBinarySearch startGlyphIds endGlyphIds glyph

lookupGPOSKerning :: GPOS -> GlyphId -> GlyphId -> Maybe Int -- Includes horizontal adjustment for advance
lookupGPOSKerning gpos@MkGPOS{pairAdjustmentTablesFormat1, pairAdjustmentTablesFormat2} glyph1 glyph2 =
  lookupSecondGlyph =<< lookupGPOSKerningPairsRef gpos glyph1
  where
    lookupSecondGlyph MkKerningPairsRef{pairSetIndex, coverageTableMeta}
      | MkCoverageTableMeta PairAdjustmentFormat1 i <- coverageTableMeta =
        let
          MkPairAdjustmentTableFormat1{pairSets} = indexArray pairAdjustmentTablesFormat1 i
        in
          if length pairSets < pairSetIndex || pairSetIndex < 0 then
            throw MalformedTTF
          else
        let
          MkPairSet{secondGlyphs, xAdvances} = indexArray pairSets pairSetIndex
          m_glyph2Index = strictBinarySearch secondGlyphs glyph2
        in fmap (indexPrimArray xAdvances) m_glyph2Index

    lookupSecondGlyph MkKerningPairsRef{coverageTableMeta}
      | MkCoverageTableMeta PairAdjustmentFormat2 i <- coverageTableMeta = do
        let paTable = indexArray pairAdjustmentTablesFormat2 i
        class1 <- lookupGlyphClass paTable.classDef1 glyph1
        class2 <- lookupGlyphClass paTable.classDef2 glyph2
        guard (class1 >= 0 && length paTable.classToKernMap > class1)
        let class2ToKernMap = indexArray paTable.classToKernMap class1
        guard (class2 >= 0 && sizeofPrimArray class2ToKernMap > class2)
        pure (indexPrimArray class2ToKernMap class2)

readGPOS :: ByteString -> GPOS
readGPOS bs_at_gpos = checkVersion bs_at_gposHeader gpos
  where
    bs_at_gposHeader  = expectRecord @S.GPOSHeader bs_at_gpos
    featureListOffset = word16_to_int bs_at_gposHeader.featureListOffset
    lookupListOffset  = word16_to_int bs_at_gposHeader.lookupListOffset
    -- scriptListOffset = ...
    -- We decided that we don't care about scripts tables, because
    -- almost all the fonts from the test data just fill all the features
    -- into array of featureIndices for each language system in the font

    kernIndices = kernIndicesInFeatureList bs_at_gpos featureListOffset
    gpos        = readGPOSTableWithKernIndices kernIndices bs_at_gpos lookupListOffset

checkVersion :: TaggedBytes S.GPOSHeader -> r -> r
checkVersion bs_at_gposHeader r =
  case (# majorVersion, minorVersion #) of
    (# 1, 0 #) -> r
    _ -> throw UnsupportedTTF
  where
    majorVersion = bs_at_gposHeader.majorVersion
    minorVersion = bs_at_gposHeader.minorVersion

data GPOS_Lookup =
  MkGPOS_Lookup {
    lookupType :: Word16,
    lookupFlag :: Word16,
    subtableOffsets :: ~[Int]
  } deriving Show

getLookupOffset :: TaggedBytes S.LookupList -> Int -> Int
getLookupOffset bs_at_lookupList = get_lookup_offset
  where
    get_lookup_offset :: Int -> Int
    get_lookup_offset lookupListIndex
      | lookupListIndex >= 0 && lookupListIndex < lookupCount =
          word16_to_int (unsafeDropTo @S.LookupOffset lookupListIndex bs_at_lookupOffsets).lookupOffset
      | otherwise = throw MalformedTTF
    lookupCount = word16_to_int bs_at_lookupList.lookupCount
    bs_at_lookupOffsets =
      expectMinLength (sizeOfArr @S.LookupOffset lookupCount) $
      atEnd bs_at_lookupList

getLookupTable :: TaggedBytes S.LookupHeader -> GPOS_Lookup
getLookupTable bs_at_lookupHeader =
  let
    lookupType    = bs_at_lookupHeader.lookupType
    lookupFlag    = bs_at_lookupHeader.lookupFlag
    subTableCount = word16_to_int bs_at_lookupHeader.subTableCount
    bs_at_subTableOffsets =
      expectMinLength (sizeOfArr @S.SubtableOffset subTableCount) $
      atEnd bs_at_lookupHeader
    getSubtableOffset i = word16_to_int (unsafeDropTo @S.SubtableOffset i bs_at_subTableOffsets).subtableOffset
    subtableOffsets = map getSubtableOffset [0 .. subTableCount - 1]
  in
    MkGPOS_Lookup{lookupType, lookupFlag, subtableOffsets}

isPairAdjustmentTable :: GPOS_Lookup -> Bool
isPairAdjustmentTable lookupTable = lookupTable.lookupType == 2

readGPOSTableWithKernIndices :: [Int] -> ByteString -> Int -> GPOS
readGPOSTableWithKernIndices kernIndices bs_at_gpos lookupListOffset =
  collectGPOS do
    let bs_at_lookupList  = expectRecordAtOffset @S.LookupList lookupListOffset bs_at_gpos
        get_lookup_offset = getLookupOffset bs_at_lookupList
    lookupOffset <- map get_lookup_offset kernIndices
    let bs_at_lookupHeader = expectRecordAtOffset @S.LookupHeader lookupOffset (untagBytes bs_at_lookupList)
        lookupTable = getLookupTable bs_at_lookupHeader
    guard (isPairAdjustmentTable lookupTable)
    subTableOffset <- lookupTable.subtableOffsets
    let
      bs_at_posFormat =
        BS.U.unsafeDrop subTableOffset $
        expectMinLength subTableOffset (untagBytes bs_at_lookupHeader)
    pure (readPairPosTable bs_at_posFormat)

readPairPosTable ::
  ByteString ->
  Either (CoverageTable PairAdjustmentTableFormat1) (CoverageTable PairAdjustmentTableFormat2)
readPairPosTable bs =
  let
    posFormat      = bs_at_pairPosTableCommon.posFormat
    coverageOffset = word16_to_int bs_at_pairPosTableCommon.coverageOffset
    valueFormat1   = bs_at_pairPosTableCommon.valueFormat1
    valueFormat2   = bs_at_pairPosTableCommon.valueFormat2
  in
  if not (valueFormat1 == 4 && valueFormat2 == 0) then
    throw UnsupportedTTF
  else
  let
    pairAdjustment =
      case posFormat of
        1 -> Left (parsePairPosTableFormat1 bs)
        2 -> Right (parsePairPosTableFormat2 bs)
        _ -> throw MalformedTTF
    bs_at_coverageTable =
      BS.U.unsafeDrop coverageOffset $
      expectMinLength coverageOffset bs
  in
    distEither $ readCoverageTable pairAdjustment bs_at_coverageTable
  where
    bs_at_pairPosTableCommon = expectRecord @S.PairPosTableCommon bs

parsePairPosTableFormat1 :: ByteString -> PairAdjustmentTableFormat1
parsePairPosTableFormat1 bs =
  createPairAdjustmentTableFormat1 pairSetCount \buf_pairSets ->
    forIndices pairSetCount \i -> do
      let
        bs_at_pairSetOffset = unsafeDropTo @S.PairSetOffset i bs_at_pairSetOffsets
        pairSetOffset = word16_to_int bs_at_pairSetOffset.pairSetOffset
        bs_at_pairSet = expectRecordAtOffset @S.PairSet pairSetOffset bs
        pairValueCount = word16_to_int bs_at_pairSet.pairValueCount
        !bs_at_pairValueRecords =
          expectMinLength (sizeOfArr @S.PairValueRecord_4_0 pairValueCount) $
          atEnd bs_at_pairSet
        pairSet = createPairSet pairValueCount \buf_secondGlyphs buf_xAdvances ->
          forIndices pairValueCount \j -> do
            let
              bs_at_pairValueRecord = unsafeDropTo @S.PairValueRecord_4_0 j bs_at_pairValueRecords
              secondGlyph = word16_to_int bs_at_pairValueRecord.secondGlyph
              xAdvance = int16_to_int bs_at_pairValueRecord.xAdvance
            writePrimArray buf_secondGlyphs j secondGlyph
            writePrimArray buf_xAdvances j xAdvance
      writeArray buf_pairSets i $! pairSet
  where
    bs_at_pairPosTableFormat1 = expectRecord @S.PairPosTableFormat1 bs
    pairSetCount         = word16_to_int bs_at_pairPosTableFormat1.pairSetCount
    bs_at_pairSetOffsets =
      expectMinLength (sizeOfArr @S.PairSetOffset pairSetCount) $
      atEnd bs_at_pairPosTableFormat1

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
    buf_xAdvances <- newPrimArray size
    cont buf_secondGlyphs buf_xAdvances
    secondGlyphs <- unsafeFreezePrimArray buf_secondGlyphs
    xAdvances <- unsafeFreezePrimArray buf_xAdvances
    pure MkPairSet{secondGlyphs, xAdvances}

parsePairPosTableFormat2 :: ByteString -> PairAdjustmentTableFormat2
parsePairPosTableFormat2 bs =
  if BS.length bs_at_class1Records < (class1Count * class2Count * class2Record_size) then
    throw MalformedTTF
  else
  let
    classToKernMap = createClassToKernMap class1Count class2Count \i j ->
      let bs_at_class2Record = BS.U.unsafeDrop (i * j * class2Record_size) bs_at_class1Records
      in int16_to_int (unsafeRead @Int16 0 bs_at_class2Record)
  in
    MkPairAdjustmentTableFormat2{classDef1, classDef2, classToKernMap}
  where
    bs_at_pairPosTableFormat2 = expectRecord @S.PairPosTableFormat2 bs

    class2Record_size = valueRecord1_size

    valueRecord1_size = 2 -- int16
    -- there is no valueRecord2_size because valueFormat2 == 0, checked in readPairPosTable

    bs_at_class1Records   = atEnd bs_at_pairPosTableFormat2

    classDef1Offset = word16_to_int bs_at_pairPosTableFormat2.classDef1Offset
    classDef2Offset = word16_to_int bs_at_pairPosTableFormat2.classDef2Offset
    class1Count     = word16_to_int bs_at_pairPosTableFormat2.class1Count
    class2Count     = word16_to_int bs_at_pairPosTableFormat2.class2Count

    bs_at_classDef1 =
      BS.U.unsafeDrop classDef1Offset $
      expectMinLength classDef1Offset bs
    bs_at_classDef2 =
      BS.U.unsafeDrop classDef2Offset $
      expectMinLength classDef2Offset bs

    classDef1 = readClassDef bs_at_classDef1
    classDef2 = readClassDef bs_at_classDef2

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
  case bs_at_classDefTableCommon.classFormat of
    1 -> readClassTableFormat1 bs
    2 -> readClassTableFormat2 bs
    _ -> throw MalformedTTF
  where
    bs_at_classDefTableCommon = expectRecord @S.ClassDefTableCommon bs

readClassTableFormat1 :: ByteString -> ClassDef
readClassTableFormat1 bs = ClassDefFormat1{startGlyphID, classValueArray}
  where
    bs_at_classDefTableFormat1 = expectRecord @S.ClassDefTableFormat1 bs
    startGlyphID = word16_to_int bs_at_classDefTableFormat1.startGlyphID
    glyphCount = word16_to_int bs_at_classDefTableFormat1.glyphCount
    bs_at_classValueArray =
      expectMinLength (sizeOfArr @S.ClassValue glyphCount) $
      atEnd bs_at_classDefTableFormat1
    classValueArray = generatePrimArray glyphCount \i ->
      let bs_at_classValue = unsafeDropTo @S.ClassValue i bs_at_classValueArray
      in word16_to_int bs_at_classValue.classValue

readClassTableFormat2 :: ByteString -> ClassDef
readClassTableFormat2 bs =
  createClassDefFormat2 classRangeCount \buf_startGlyphIds buf_endGlyphIds buf_classes ->
    forIndices classRangeCount \i -> do
      let
        bs_at_classRangeRecord = unsafeDropTo @S.ClassRangeRecord i bs_at_classRangeRecords
        startGlyphID = word16_to_int bs_at_classRangeRecord.startGlyphID
        endGlyphID = word16_to_int bs_at_classRangeRecord.endGlyphID
        class_ = word16_to_int bs_at_classRangeRecord.class_
      writePrimArray buf_startGlyphIds i startGlyphID
      writePrimArray buf_endGlyphIds i endGlyphID
      writePrimArray buf_classes i class_
  where
    bs_at_classDefTableFormat2 = expectRecord @S.ClassDefTableFormat2 bs
    classRangeCount = word16_to_int bs_at_classDefTableFormat2.classRangeCount
    bs_at_classRangeRecords =
      expectMinLength (sizeOfArr @S.ClassRangeRecord classRangeCount) $
      atEnd bs_at_classDefTableFormat2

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
  case bs_at_coverageTableCommon.coverageFormat of
    1 -> readCoverageTableFormat1 meta bs
    2 -> readCoverageTableFormat2 meta bs
    _ -> throw MalformedTTF
  where
    bs_at_coverageTableCommon = expectRecord @S.CoverageTableCommon bs

readCoverageTableFormat1 :: m -> ByteString -> CoverageTable m
readCoverageTableFormat1 meta bs =
    MkCoverageTableFormat1{meta, glyphArray}
  where
    bs_at_coverageTableFormat1 = expectRecord @S.CoverageTableFormat1 bs
    glyphCount = word16_to_int bs_at_coverageTableFormat1.glyphCount
    bs_at_glyphArray =
      expectMinLength (sizeOfArr @S.CoverageGlyphID glyphCount) $
      atEnd bs_at_coverageTableFormat1
    glyphArray = generatePrimArray glyphCount \i ->
      let bs_at_glyph = unsafeDropTo @S.CoverageGlyphID i bs_at_glyphArray
      in word16_to_int bs_at_glyph.glyphID

readCoverageTableFormat2 :: m -> ByteString -> CoverageTable m
readCoverageTableFormat2 meta bs =
  createCoverageTableFormat2 meta rangeCount
    \ buf_startGlyphIds
      buf_endGlyphIds
      buf_startCoverageIndices ->
    forIndices rangeCount \i -> do
      let
        bs_at_rangeRecord = unsafeDropTo @S.CoverageRangeRecord i bs_at_rangeRecords
        startGlyphId = word16_to_int bs_at_rangeRecord.startGlyphID
        endGlyphId = word16_to_int bs_at_rangeRecord.endGlyphID
        startCoverageIndex = word16_to_int bs_at_rangeRecord.startCoverageIndex
      writePrimArray buf_startGlyphIds i startGlyphId
      writePrimArray buf_endGlyphIds i endGlyphId
      writePrimArray buf_startCoverageIndices i startCoverageIndex
  where
    bs_at_coverageTableFormat2 = expectRecord @S.CoverageTableFormat2 bs
    rangeCount = word16_to_int bs_at_coverageTableFormat2.rangeCount
    bs_at_rangeRecords =
      expectMinLength (sizeOfArr @S.CoverageRangeRecord rangeCount) $
      atEnd bs_at_coverageTableFormat2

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

data GPOS_FeatureRecord =
  MkGPOS_FeatureRecord {
    featureTag :: Word32,
    featureOffset :: Int
  } deriving (Eq, Ord, Show)

getFeatureRecords :: TaggedBytes S.FeatureList -> [GPOS_FeatureRecord]
getFeatureRecords bs_at_featureList =
  nubOrd do -- Sometimes we get duplicates, e.g. in STIXTwoText-Regular.ttf
    i <- [0 .. featureCount - 1]
    let bs_at_featureRecord = unsafeDropTo @S.FeatureRecord i bs_at_featureRecords
        featureTag    = bs_at_featureRecord.featureTag
        featureOffset = word16_to_int bs_at_featureRecord.featureOffset
    [MkGPOS_FeatureRecord{featureTag, featureOffset}]
  where
    featureCount = word16_to_int bs_at_featureList.featureCount
    bs_at_featureRecords =
      expectMinLength (sizeOfArr @S.FeatureRecord featureCount) $
      atEnd bs_at_featureList

filterKernFeatureRecords :: [GPOS_FeatureRecord] -> [GPOS_FeatureRecord]
filterKernFeatureRecords = filter (\r -> r.featureTag == kernTag)
  where
    kernTag = 0x6b65726e -- "kern"

featureLookupListIndices :: TaggedBytes S.FeatureTable -> [Int]
featureLookupListIndices bs_at_featureTable =
    map readLookupListIndex [0 .. lookupIndexCount - 1]
  where
    lookupIndexCount = word16_to_int bs_at_featureTable.lookupIndexCount
    bs_at_lookupListIndices =
      expectMinLength (sizeOfArr @S.LookupListIndex lookupIndexCount) $
      atEnd bs_at_featureTable
    readLookupListIndex i =
      word16_to_int (unsafeDropTo @S.LookupListIndex i bs_at_lookupListIndices).lookupListIndex

checkFeatureParamsOffset :: TaggedBytes S.FeatureTable -> r -> r
checkFeatureParamsOffset bs_at_featureTable r
  | bs_at_featureTable.featureParamsOffset == 0 = r
  | otherwise = throw UnsupportedTTF

kernIndicesInFeatureList :: ByteString -> Int -> [Int]
kernIndicesInFeatureList bs_at_gpos featureListOffset =
  do
    MkGPOS_FeatureRecord{featureOffset} <- filterKernFeatureRecords (getFeatureRecords bs_at_featureList)
    let bs_at_featureTable = expectRecordAtOffset @S.FeatureTable featureOffset (untagBytes bs_at_featureList)
    checkFeatureParamsOffset bs_at_featureTable $
      featureLookupListIndices bs_at_featureTable
  where
    bs_at_featureList = expectRecordAtOffset @S.FeatureList featureListOffset bs_at_gpos

data GPOS_DebugView =
  MkGPOS_DebugView {
    featureRecords :: [GPOS_FeatureRecord],
    kernIndices :: [Int],
    lookupTables :: [(Int, GPOS_Lookup)]
  }
  deriving (Show)

readGPOS_DebugView :: ByteString -> GPOS_DebugView
readGPOS_DebugView bs_at_gpos =
  checkVersion bs_at_gposHeader $
    MkGPOS_DebugView {
      featureRecords,
      kernIndices,
      lookupTables
    }
  where
    bs_at_gposHeader  = expectRecord @S.GPOSHeader bs_at_gpos
    featureListOffset = word16_to_int bs_at_gposHeader.featureListOffset
    lookupListOffset  = word16_to_int bs_at_gposHeader.lookupListOffset
    bs_at_featureList = expectRecordAtOffset @S.FeatureList featureListOffset bs_at_gpos
    featureRecords    = getFeatureRecords bs_at_featureList
    kernIndices       = kernIndicesInFeatureList bs_at_gpos featureListOffset
    bs_at_lookupList  = expectRecordAtOffset @S.LookupList lookupListOffset bs_at_gpos
    lookupTables      = do
      lookupOffset <- map (getLookupOffset bs_at_lookupList) kernIndices
      let bs_at_lookupHeader = expectRecordAtOffset @S.LookupHeader lookupOffset (untagBytes bs_at_lookupList)
          lookupTable = getLookupTable bs_at_lookupHeader
      [(lookupOffset, lookupTable)]