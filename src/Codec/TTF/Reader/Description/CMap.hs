{-# LANGUAGE QualifiedDo, TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}
module Codec.TTF.Reader.Description.CMap (
    readCMapDSL,
    CMap(..)
  ) where

import Data.Primitive.PrimArray
import Control.DeepSeq

import Codec.TTF.Reader.DSL (RawAst)
import Codec.TTF.Reader.DSL qualified as DSL
import Codec.TTF.Reader.DSL.Alts qualified as Alts

-- Character to Glyph Index Mapping Table
data CMap =
  MkCMapFormat4
    (PrimArray Int)   -- endCodes        (length = segCount, elements sorted in ascending order)
    (PrimArray Int)   -- startCodes      (length = segCount)
    (PrimArray Int)   -- idDeltas        (length = segCount)
    (PrimArray Int)   -- idRangeOffsets  (length = segCount)
    (PrimArray Int)   -- glyphIdArray    (unknown length)
  deriving (Show, Eq)

instance NFData CMap where
  rnf (MkCMapFormat4 a b c d e) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d `seq` rnf e

isUnicodeSubtable :: Word -> Word -> Bool
isUnicodeSubtable platformID encodingID =
  (platformID == 0 && encodingID >= 0 && encodingID <= 4) ||
  (platformID == 3 && encodingID == 1)

readCMapDSL :: RawAst CMap
readCMapDSL = DSL.do
  start <- DSL.checkpoint
  DSL.skip @Int 2
  numTables <- DSL.toInt DSL.getWord16
  subtableOffset <- DSL.toInt $ DSL.one_ numTables DSL.do
    platformID     <- DSL.getWord16
    encodingID     <- DSL.getWord16
    subtableOffset <- DSL.getWord32
    DSL.ifThenElse (DSL.pure_ [||isUnicodeSubtable||] platformID encodingID)
      (DSL.accept subtableOffset)
      DSL.next
  DSL.fromCheckpoint start
  DSL.skip subtableOffset
  readEncodingSubtableDSL

readEncodingSubtableDSL :: RawAst CMap
readEncodingSubtableDSL = DSL.do
  format <- DSL.getWord16
  DSL.case_ format Alts.do
    [p|4|] DSL.:-> readEncodingSubtableFormat4DSL
    [p|_|] DSL.:-> DSL.ThrowUnsupportedTTF
    Alts.endAlts

readEncodingSubtableFormat4DSL :: RawAst CMap
readEncodingSubtableFormat4DSL = DSL.do
  DSL.skip @Int 4
  segCountX2 <- DSL.getWord16
  segCount <- DSL.toInt $ DSL.pure_ [||div2||] segCountX2
  DSL.skip @Int 6

  endCodes       <- DSL.replicateIx segCount (DSL.toInt DSL.getWord16)
  DSL.skip @Int 2
  startCodes     <- DSL.replicateIx segCount (DSL.toInt DSL.getWord16)
  idDeltas       <- DSL.replicateIx segCount (DSL.toInt DSL.getInt16)
  idRangeOffsets <- DSL.replicateIx segCount (DSL.toInt DSL.getInt16)

  glyphLength  <- DSL.InputLen
  glyphCount   <- DSL.pure_ [||div2||] glyphLength
  glyphIdArray <- DSL.replicateIx glyphCount (DSL.toInt DSL.getWord16)

  DSL.pure_ [||MkCMapFormat4||] endCodes startCodes idDeltas idRangeOffsets glyphIdArray

div2 :: Integral a => a -> a
div2 x = div x 2
