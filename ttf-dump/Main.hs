module Main where

import Codec.TTF.Reader
import qualified Data.Map as M
import qualified Data.ByteString as BS
import Data.Char
import Data.Word
import Data.Foldable
import Data.Bits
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
        glyphsList = gposKerningToList gpos

      putStrLn "Feature records:"
      for_ gpos_debug_view.featureRecords \featureRecord -> do
        putStrLn ('\t' : pprFeatureRecord featureRecord)
      putStrLn $ "Kern indices: "   ++ show gpos_debug_view.kernIndices
      putStrLn "Lookup tables:"
      for_ gpos_debug_view.lookupTables \(lookupOffset, lookupTable) -> do
        putStrLn ("\tLookup table at offset " ++ show lookupOffset)
        putStrLn ("\t\tlookupType      = " ++ show lookupTable.lookupType)
        putStrLn ("\t\tlookupFlag      = " ++ show lookupTable.lookupFlag)
        putStrLn ("\t\tsubtableOffsets = " ++ show lookupTable.subtableOffsets)

      for_ glyphsList \(gl1, gl2, xAdvance) -> do
        let
          printGlyph gl = case glyphToChar M.!? gl of
            Nothing -> putStr (showHex gl "")
            Just a -> putStr ['\'', a, '\'']

        printGlyph gl1
        putChar ' '
        printGlyph gl2
        putChar ' '
        print xAdvance
    _ -> putStrLn "Can't parse options! USAGE: ttf-dump gpos FILENAME.ttf"

decodeFeatureTag :: Word32 -> String
decodeFeatureTag w = [c 24, c 16, c 8, c 0]
  where
    c offset = chr (fromIntegral (fromIntegral (unsafeShiftR w offset) :: Word8))

pprFeatureRecord :: GPOS_FeatureRecord -> String
pprFeatureRecord featureRecord =
  show (decodeFeatureTag featureRecord.featureTag, featureRecord.featureOffset)