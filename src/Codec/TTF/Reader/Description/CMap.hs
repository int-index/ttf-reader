{-# LANGUAGE QualifiedDo, TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}
module Codec.TTF.Reader.Description.CMap (
    readCMapDSL,
    readEncodingSubtableFormat4DSL,
    CMap(..)
  ) where

import Data.Primitive.PrimArray
import Control.DeepSeq

import Codec.TTF.Reader.DSL as DSL
import Codec.TTF.Reader.DSL.Alts as Alts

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
  start <- checkpoint
  skip @Int 2
  numTables <- toInt getWord16
  subtableOffset <- toInt $ one_ numTables DSL.do
    platformID     <- getWord16
    encodingID     <- getWord16
    subtableOffset <- getWord32
    ifThenElse (pure_ [||isUnicodeSubtable||] platformID encodingID)
      (accept subtableOffset)
      next
  fromCheckpoint start
  skip subtableOffset
  readEncodingSubtableDSL

readEncodingSubtableDSL :: RawAst CMap
readEncodingSubtableDSL = DSL.do
  format <- getWord16
  case_ format Alts.do
    [p|4|] :-> readEncodingSubtableFormat4DSL
    [p|_|] :-> ThrowUnsupportedTTF
    endAlts

readEncodingSubtableFormat4DSL :: RawAst CMap
readEncodingSubtableFormat4DSL = DSL.do
  skip @Int 4
  segCountX2 <- getWord16
  segCount <- toInt $ pure_ [||div2||] segCountX2
  skip @Int 6

  endCodes       <- replicateIx segCount (toInt getWord16)
  skip @Int 2
  startCodes     <- replicateIx segCount (toInt getWord16)
  idDeltas       <- replicateIx segCount (toInt getInt16)
  idRangeOffsets <- replicateIx segCount (toInt getInt16)

  glyphLength  <- InputLen
  glyphCount   <- pure_ [||div2||] glyphLength
  glyphIdArray <- replicateIx glyphCount (toInt getWord16)

  pure_ [||MkCMapFormat4||] endCodes startCodes idDeltas idRangeOffsets glyphIdArray

div2 :: Integral a => a -> a
div2 x = div x 2
