module Main (main) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Traversable
import System.FilePath
import System.Directory
import Test.Tasty.Bench
import Codec.TTF.Reader

main :: IO ()
main = do
  fonts <- loadFonts
  let ?fonts = fonts in defaultMain benchmarks

newtype Fonts = MkFonts [(FilePath, ByteString)]

loadFonts :: IO Fonts
loadFonts = do
  let fontsPath = "test/data/fonts/"
  fontFileNames <- listDirectory fontsPath
  pairs <-
    for fontFileNames \fontFileName -> do
      let fontFilePath = fontsPath </> fontFileName
      bs <- BS.readFile fontFilePath
      return (fontFileName, bs)
  return (MkFonts pairs)

benchmarks :: (?fonts :: Fonts) => [Benchmark]
benchmarks =
  [ bench fontFileName (whnf bfontparse bs) | (fontFileName, bs) <- pairs ]
  where
    MkFonts pairs = ?fonts

bfontparse :: ByteString -> ()
bfontparse bs = ()
  where
    !tableRecords = readTableDirectory bs
    !_cmap = readCMap (getTableData bs (lookupTableRecord tableRecords TableTag_cmap))
    !_numGlyphs = readNumGlyphs (getTableData bs (lookupTableRecord tableRecords TableTag_maxp))
    !_m_tableData_kern =
      case lookupTableRecord tableRecords TableTag_kern of
        NoTableRecord -> Nothing
        tableRecord_kern -> Just $! readKern (getTableData bs tableRecord_kern)
    !_m_tableData_GPOS =
      case lookupTableRecord tableRecords TableTag_GPOS of
        NoTableRecord -> Nothing
        tableRecord_GPOS -> Just $! readGPOS (getTableData bs tableRecord_GPOS)
