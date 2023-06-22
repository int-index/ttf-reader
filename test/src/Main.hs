module Main (main) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS
import qualified Foreign.Marshal.Array as FFI
import qualified Foreign.Ptr as FFI
import Codec.TTF.Reader
import qualified FreeType
import Data.Foldable (for_)
import qualified Data.Char as Char
import Data.Word
import Data.Traversable
import Control.Exception
import Control.DeepSeq
import Control.Monad (when)
import GHC.IsList (toList)
import System.FilePath
import System.Directory
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = do
  fonts <- loadFonts
  let ?fonts = fonts in defaultMain tests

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

forFonts :: (?fonts :: Fonts) => TestName -> (TestName -> ByteString -> TestTree) -> TestTree
forFonts name cont =
    testGroup name [ cont fontFileName bs | (fontFileName, bs) <- pairs ]
  where
    MkFonts pairs = ?fonts

tests :: (?fonts :: Fonts) => TestTree
tests =
  testGroup "ttf-reader tests"
    [
      nfTests,
      ftTests
    ]

nfTests :: (?fonts :: Fonts) => TestTree
nfTests =
  testGroup "read and evaluate to normal form"
    [
      forFonts "readFontFormat" \name bs ->
        testCase name (evaluate (rnf (readFontFormat bs))),
      forFonts "readTableDirectory" \name bs ->
        testCase name (evaluate (rnf (readTableDirectory bs))),
      forFonts "readCMap" \name bs ->
        let tableRecords = readTableDirectory bs
            tableRecord_cmap = lookupTableRecord tableRecords TableTag_cmap
            tableData_cmap = getTableData bs tableRecord_cmap
        in testCase name (evaluate (rnf (readCMap tableData_cmap))),
      forFonts "readNumGlyphs" \name bs ->
        let tableRecords = readTableDirectory bs
            tableRecord_maxp = lookupTableRecord tableRecords TableTag_maxp
            tableData_maxp = getTableData bs tableRecord_maxp
        in testCase name (evaluate (rnf (readNumGlyphs tableData_maxp))),
      forFonts "readKern" \name bs ->
        let tableRecords = readTableDirectory bs
            m_tableData_kern =
              case lookupTableRecord tableRecords TableTag_kern of
                NoTableRecord -> Nothing
                tableRecord_kern -> Just (getTableData bs tableRecord_kern)
            m_kern = fmap readKern m_tableData_kern
        in testCase name (evaluate (rnf m_kern)),
      forFonts "readGPOS" \name bs ->
        let tableRecords = readTableDirectory bs
            m_tableData_GPOS =
              case lookupTableRecord tableRecords TableTag_GPOS of
                NoTableRecord -> Nothing
                tableRecord_GPOS -> Just (getTableData bs tableRecord_GPOS)
            m_GPOS = fmap readGPOS m_tableData_GPOS
        in testCase name (evaluate (rnf m_GPOS))

    ]

withFtFontFace :: ByteString -> (FreeType.FT_Face -> IO a) -> IO a
withFtFontFace bs cont =
  FreeType.ft_With_FreeType \ftlib -> do
    (bsBuffer, bsLen) <- do
      BS.unsafeUseAsCStringLen bs \(bsPtr, bsLen) -> do
        bsBuffer <- FFI.mallocArray bsLen
        FFI.copyArray bsBuffer bsPtr bsLen
        return (FFI.castPtr bsBuffer, fromIntegral bsLen)
    bracket
      (FreeType.ft_New_Memory_Face ftlib bsBuffer bsLen 0)
      FreeType.ft_Done_Face
      cont

ftTests :: (?fonts :: Fonts) => TestTree
ftTests =
  testGroup "compare to freetype2"
    [
      forFonts "lookupGlyphId = ft_Get_Char_index" \name bs ->
        testCase name do
          let tableRecords = readTableDirectory bs
              tableRecord_cmap = lookupTableRecord tableRecords TableTag_cmap
              cmap = readCMap (getTableData bs tableRecord_cmap)
          withFtFontFace bs \ftface -> do
            -- Basic multilingual plane [0x0000..0xFFFF]
            for_ [minBound .. maxBound :: Word16] \i -> do
              let glyph_id = lookupGlyphId cmap (Char.chr (fromIntegral i))
              freetype_glyph_id <- fromIntegral <$> FreeType.ft_Get_Char_Index ftface (fromIntegral i)
              glyph_id @=? freetype_glyph_id,
      forFonts "lookupKern = ft_Get_Kerning" \name bs ->
        testCase name do
          let tableRecords = readTableDirectory bs
              tableRecord_kern = lookupTableRecord tableRecords TableTag_kern
              has_kern = tableRecord_kern.offset /= 0
          withFtFontFace bs \ftface -> do
            freetype_has_kern <- FreeType.FT_HAS_KERNING ftface
            has_kern @=? freetype_has_kern
            when has_kern do
              let kern = readKern (getTableData bs tableRecord_kern)
              for_ (toList kern) \(left, right, value) -> do
                FreeType.FT_Vector{vX = fromIntegral -> freetype_kern_value} <-
                  FreeType.ft_Get_Kerning ftface (fromIntegral left) (fromIntegral right) FreeType.FT_KERNING_UNSCALED
                value @=? freetype_kern_value
    ]
