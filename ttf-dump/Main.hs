module Main where

import Codec.TTF.Reader
import qualified Data.Map as M
import qualified Data.ByteString as BS
import Data.Char
import Data.Foldable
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
        gpos = readGPOS (getTableData bs (lookupTableRecord d TableTag_GPOS))
        glyphToChar = M.fromList [(gl, cp) | cp <- map chr [0 .. 0xFFFF], let gl = lookupGlyphId cmap cp, gl /= NoGlyphId ]
        glyphsList = gposKerningToList gpos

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
