module Main where

import Codec.TTF.Reader
import Control.Monad
import qualified Data.Map as M
import qualified Data.ByteString as BS
import Data.Char
import Data.Word
import Data.Foldable
import Data.Maybe
import Data.Bits
import Data.Primitive.Array
import Data.Primitive.PrimArray
import System.Environment
import Numeric

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["gpos", ttfFile ] -> do
      bs <- BS.readFile ttfFile
      let
        d = readTableDirectory bs
        cmap = readCMap (getTableData bs (lookupTableRecord d TableTag_cmap))
        gpos_bs = getTableData bs (lookupTableRecord d TableTag_GPOS)
        gpos = readGPOS gpos_bs
        gpos_debug_view = readGPOS_DebugView gpos_bs
        glyphToChar = M.fromList [(gl, cp) | cp <- map chr [0 .. 0xFFFF], let gl = lookupGlyphId cmap cp, gl /= NoGlyphId ]
        pprGlyph gl =
          case glyphToChar M.!? gl of
            Nothing -> showHex gl ""
            Just a -> ['\'', a, '\'']
        pprGlyphs = unwords . map pprGlyph

      putStrLn $
        if gpos == gposFromDebugView gpos_debug_view
        then "Sanity check OK: gpos and gpos_debug_view are consistent"
        else "Sanity check FAILED: gpos and gpos_debug_view are not consistent"

      putStrLn "Feature records:"
      for_ gpos_debug_view.featureRecords \featureRecord -> do
        putStrLn ('\t' : pprFeatureRecord featureRecord)
      putStrLn $ "Kern indices: "   ++ show gpos_debug_view.kernIndices
      putStrLn $ "Lookup list: "    ++ show (gposLookupListToOffsets gpos_debug_view.lookupList)
      putStrLn "Kern lookup tables:"
      for_ gpos_debug_view.kernLookupTables \lookupTable -> do
        putStrLn ("\tLookup table at offset " ++ show lookupTable.offset)
        putStrLn ("\t\tlookupType      = " ++ show lookupTable.lookupType)
        putStrLn ("\t\tlookupFlag      = " ++ show lookupTable.lookupFlag)
        putStrLn ("\t\tsubtableOffsets = " ++ show lookupTable.subtableOffsets)
      putStrLn "PairPos subtables:"
      for_ gpos_debug_view.pairPosCommon \pairPosCommon -> do
        putStrLn ("\tPairPos subtable at offset " ++ show pairPosCommon.subtableOffset)
        putStrLn ("\t\tposFormat      = " ++ show pairPosCommon.posFormat)
        putStrLn ("\t\tcoverageOffset = " ++ show pairPosCommon.coverageOffset)
      putStrLn "Coverage tables:"
      for_ (zip [0::Int ..] gpos_debug_view.coverageTables) \(i, coverageTable) -> do
        putStrLn ("\tCoverage table #" ++ show i)
        case coverageTable of
          MkCoverageTableFormat1{glyphArray} -> do
            putStrLn ("\t\tcoverageFormat = 1")
            let n = sizeofPrimArray glyphArray
            putStrLn ("\t\t@0 .. @" ++ show (n - 1) ++ " : " ++ pprGlyphs (primArrayToList glyphArray))
          MkCoverageTableFormat2{startGlyphIds, endGlyphIds, startCoverageIndices} -> do
            putStrLn ("\t\tcoverageFormat = 2")
            let rangeRecords = zip3
                  (primArrayToList startGlyphIds)
                  (primArrayToList endGlyphIds)
                  (primArrayToList startCoverageIndices)
            for_ rangeRecords \(startGlyphId, endGlyphId, startCoverageIndex) -> do
              let endCoverageIndex = startCoverageIndex + (endGlyphId - startGlyphId)
              putStrLn ("\t\t@" ++ show startCoverageIndex ++ " .. @" ++ show endCoverageIndex ++ " : " ++
                pprGlyphs [startGlyphId .. endGlyphId])
      putStrLn "Pair adjustment tables:"
      for_ (zip [0::Int ..] gpos_debug_view.pairAdjustmentTables) \(i, pairAdjustmentTable) -> do
        putStrLn ("\tPair adjustment table #" ++ show i)
        case pairAdjustmentTable of
          MkPairAdjustmentTableFormat1{pairSets} -> do
            putStrLn ("\t\tposFormat    = 1")
            putStrLn ("\t\tpairSetCount = " ++ show (sizeofArray pairSets))
            for_ (zip [0::Int ..] (toList pairSets)) \(j, pairSet) -> do
              putStrLn ("\t\t\t@" ++ show j ++ " : " ++ pprPairSet pprGlyph pairSet)
          MkPairAdjustmentTableFormat2{classDef1, classDef2, classToKernMap} -> do
            putStrLn "\t\tposFormat = 2"
            let printClassDef classDef = do
                  case classDef of
                    ClassDefFormat1{} -> putStrLn "\t\t\tclassFormat = 1"
                    ClassDefFormat2{} -> putStrLn "\t\t\tclassFormat = 2"
                  for_ (reifyClassDef classDef) \(cls, glyphs) -> do
                    putStrLn ("\t\t\t$" ++ show cls ++ " : " ++ pprGlyphs glyphs)
            putStrLn "\t\tclassDef1:"
            printClassDef classDef1
            putStrLn "\t\tclassDef2:"
            printClassDef classDef2
            putStrLn "\t\tKerning values:"
            for_ (zip [0::Int ..] (toList classToKernMap)) \(cls1, class2ToKernMap) ->
              for_ (zip [0::Int ..] (primArrayToList class2ToKernMap)) \(cls2, kern) ->
                when (kern /= 0) do
                  putStrLn ("\t\t\t$" ++ show cls1 ++ " $" ++ show cls2 ++ " : " ++ show kern)

      let glyphsList = [(gl1, gl2, xAdvance)
                       | gl1 <- [0 .. 255]
                       , gl2 <- [0 .. 255]
                       , xAdvance <- maybeToList (lookupGPOSKerning gpos gl1 gl2)
                       , xAdvance /= 0 ]

      for_ glyphsList \(gl1, gl2, xAdvance) ->
        when (xAdvance /= 0) do
          putStrLn $ pprGlyph gl1 ++ " " ++ pprGlyph gl2 ++ " " ++ show xAdvance
    _ -> putStrLn "Can't parse options! USAGE: ttf-dump gpos FILENAME.ttf"

decodeFeatureTag :: Word32 -> String
decodeFeatureTag w = [c 24, c 16, c 8, c 0]
  where
    c offset = chr (fromIntegral (fromIntegral (unsafeShiftR w offset) :: Word8))

pprFeatureRecord :: GPOS_FeatureRecord -> String
pprFeatureRecord featureRecord =
  show (decodeFeatureTag featureRecord.featureTag, featureRecord.featureOffset)

pprPairSet :: (GlyphId -> String) -> PairSet -> String
pprPairSet pprGlyph pairSet =
  unwords [ "(" ++ pprGlyph glyph2 ++ " " ++ show xadvance ++ ")"
          | (glyph2, xadvance) <- pairSetToList pairSet ]