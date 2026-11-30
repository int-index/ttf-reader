module Codec.TTF.Reader.Glyf
  ( Glyph(..),
    GlyphBounds(..),
    Contour,
    ContourPoint(..),
    GlyphComponent(..),
    ComponentPlacement(..),
    ComponentTransform(..),
    identityTransform,
    readGlyph,
  ) where

import Control.DeepSeq (NFData(..), rwhnf)
import Control.Exception (throw)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS.U
import Data.Int (Int8)
import Data.Word (Word8)

import Codec.TTF.Reader.CMap (GlyphId)
import Codec.TTF.Reader.Common
import Codec.TTF.Reader.Loca (Loca, lookupGlyphRange)
import qualified Codec.TTF.Reader.Schema.Glyf as S

data Glyph =
    EmptyGlyph
  | SimpleGlyph GlyphBounds [Contour]
  | CompositeGlyph GlyphBounds [GlyphComponent]
  deriving (Eq, Show)

instance NFData Glyph where
  rnf EmptyGlyph = ()
  rnf (SimpleGlyph bounds contours) = rnf bounds `seq` rnf contours
  rnf (CompositeGlyph bounds components) = rnf bounds `seq` rnf components

data GlyphBounds =
  MkGlyphBounds {
    xMin :: Int,
    yMin :: Int,
    xMax :: Int,
    yMax :: Int
  }
  deriving (Eq, Show)

instance NFData GlyphBounds where
  rnf = rwhnf

type Contour = [ContourPoint]

data ContourPoint =
  MkContourPoint {
    x :: Int,
    y :: Int,
    onCurve :: Bool
  }
  deriving (Eq, Show)

instance NFData ContourPoint where
  rnf = rwhnf

data GlyphComponent =
  MkGlyphComponent {
    glyphId :: GlyphId,
    placement :: ComponentPlacement,
    transform :: ComponentTransform,
    scaledOffset :: Bool
  }
  deriving (Eq, Show)

instance NFData GlyphComponent where
  rnf = rwhnf

data ComponentPlacement =
    ComponentOffset Int Int
  | ComponentAnchor Int Int
  deriving (Eq, Show)

instance NFData ComponentPlacement where
  rnf = rwhnf

data ComponentTransform =
  MkComponentTransform {
    xx :: Double,
    xy :: Double,
    yx :: Double,
    yy :: Double
  }
  deriving (Eq, Show)

instance NFData ComponentTransform where
  rnf = rwhnf

identityTransform :: ComponentTransform
identityTransform = MkComponentTransform 1 0 0 1

readGlyph :: Loca -> ByteString -> GlyphId -> Maybe Glyph
readGlyph loca bs glyphId =
  case lookupGlyphRange loca glyphId of
    Nothing -> Nothing
    Just (_, 0) -> Just EmptyGlyph
    Just (offset, len) ->
      Just $ decodeGlyph $
        BS.U.unsafeTake len $
        BS.U.unsafeDrop offset $
        expectMinLength (offset + len) bs

decodeGlyph :: ByteString -> Glyph
decodeGlyph bs =
  if numberOfContours >= 0 then
    SimpleGlyph bounds (decodeSimple numberOfContours body)
  else
    CompositeGlyph bounds (decodeComponents body)
  where
    bs_at_glyphHeader = expectRecord @S.GlyphHeader bs
    body = atEnd bs_at_glyphHeader
    numberOfContours = int16_to_int bs_at_glyphHeader.numberOfContours
    bounds =
      MkGlyphBounds {
        xMin = int16_to_int bs_at_glyphHeader.xMin,
        yMin = int16_to_int bs_at_glyphHeader.yMin,
        xMax = int16_to_int bs_at_glyphHeader.xMax,
        yMax = int16_to_int bs_at_glyphHeader.yMax
      }

decodeSimple :: Int -> ByteString -> [Contour]
decodeSimple numberOfContours bs =
  if and (zipWith (<) endPoints (drop 1 endPoints)) then
    splitContours endPoints points
  else
    throw MalformedTTF
  where
    endPoints = [word16_to_int (word16At bs (2 * i)) | i <- [0 .. numberOfContours - 1]]
    numPoints =
      case reverse endPoints of
        [] -> 0
        lastPoint : _ -> lastPoint + 1
    instructionLength = word16_to_int (word16At bs (2 * numberOfContours))
    (flags, xOffset) = readFlags bs (2 * numberOfContours + 2 + instructionLength) numPoints
    (xs, yOffset) = readCoordinates bs xOffset xShortVector xSameOrPositive flags
    (ys, _) = readCoordinates bs yOffset yShortVector ySameOrPositive flags
    points = zipWith3 mkPoint xs ys flags
    mkPoint px py flag = MkContourPoint px py (flag .&. onCurvePoint /= 0)

readFlags :: ByteString -> Int -> Int -> ([Word8], Int)
readFlags bs = go []
  where
    go acc offset remaining
      | remaining <= 0 = (reverse acc, offset)
      | flag .&. repeatFlag /= 0 =
          if count > remaining then
            throw MalformedTTF
          else
            go (replicate count flag ++ acc) (offset + 2) (remaining - count)
      | otherwise = go (flag : acc) (offset + 1) (remaining - 1)
      where
        flag = byteAt bs offset
        count = 1 + word8_to_int (byteAt bs (offset + 1))

readCoordinates :: ByteString -> Int -> Word8 -> Word8 -> [Word8] -> ([Int], Int)
readCoordinates bs start shortVector sameOrPositive = go [] start 0
  where
    go acc offset value flags =
      case flags of
        [] -> (reverse acc, offset)
        flag : rest
          | flag .&. shortVector /= 0 ->
              let
                delta = word8_to_int (byteAt bs offset)
                value' = if flag .&. sameOrPositive /= 0 then value + delta else value - delta
              in
                go (value' : acc) (offset + 1) value' rest
          | flag .&. sameOrPositive /= 0 ->
              go (value : acc) offset value rest
          | otherwise ->
              let value' = value + int16_to_int (int16At bs offset)
              in go (value' : acc) (offset + 2) value' rest

splitContours :: [Int] -> [ContourPoint] -> [Contour]
splitContours = go 0
  where
    go _ [] _ = []
    go start (end : ends) points = contour : go (end + 1) ends rest
      where
        (contour, rest) = splitAt (end - start + 1) points

decodeComponents :: ByteString -> [GlyphComponent]
decodeComponents bs = go 0
  where
    go offset =
      component : if flags .&. moreComponents /= 0 then go next else []
      where
        bs_at_componentHeader = expectRecordAtOffset @S.ComponentHeader offset bs
        flags = bs_at_componentHeader.flags
        argsOffset = offset + 4
        xyValues = flags .&. argsAreXYValues /= 0

        (arg1, arg2, transformOffset)
          | flags .&. arg1And2AreWords /= 0 =
              if xyValues then
                (int16_to_int (int16At bs argsOffset), int16_to_int (int16At bs (argsOffset + 2)), argsOffset + 4)
              else
                (word16_to_int (word16At bs argsOffset), word16_to_int (word16At bs (argsOffset + 2)), argsOffset + 4)
          | xyValues =
              (int8_to_int (byteAt bs argsOffset), int8_to_int (byteAt bs (argsOffset + 1)), argsOffset + 2)
          | otherwise =
              (word8_to_int (byteAt bs argsOffset), word8_to_int (byteAt bs (argsOffset + 1)), argsOffset + 2)

        (componentTransform, next)
          | flags .&. weHaveAScale /= 0 =
              let scale = f2dot14At bs transformOffset
              in (MkComponentTransform scale 0 0 scale, transformOffset + 2)
          | flags .&. weHaveAnXAndYScale /= 0 =
              ( MkComponentTransform (f2dot14At bs transformOffset) 0 0 (f2dot14At bs (transformOffset + 2))
              , transformOffset + 4
              )
          | flags .&. weHaveATwoByTwo /= 0 =
              ( MkComponentTransform {
                  xx = f2dot14At bs transformOffset,
                  yx = f2dot14At bs (transformOffset + 2),
                  xy = f2dot14At bs (transformOffset + 4),
                  yy = f2dot14At bs (transformOffset + 6)
                }
              , transformOffset + 8
              )
          | otherwise =
              (identityTransform, transformOffset)

        component =
          MkGlyphComponent {
            glyphId = word16_to_int bs_at_componentHeader.glyphIndex,
            placement = if xyValues then ComponentOffset arg1 arg2 else ComponentAnchor arg1 arg2,
            transform = componentTransform,
            scaledOffset = flags .&. scaledComponentOffset /= 0 && flags .&. unscaledComponentOffset == 0
          }

byteAt :: ByteString -> Int -> Word8
byteAt bs i =
  if i >= 0 && i < BS.length bs then
    BS.U.unsafeIndex bs i
  else
    throw MalformedTTF

word16At :: ByteString -> Int -> Word16
word16At bs i = unsafeRead i (expectMinLength (i + 2) bs)

int16At :: ByteString -> Int -> Int16
int16At bs i = unsafeRead i (expectMinLength (i + 2) bs)

f2dot14At :: ByteString -> Int -> Double
f2dot14At bs i = fromIntegral (int16At bs i) / 16384

word8_to_int :: Word8 -> Int
word8_to_int = fromIntegral

int8_to_int :: Word8 -> Int
int8_to_int w = fromIntegral (fromIntegral w :: Int8)

onCurvePoint, xShortVector, yShortVector, repeatFlag, xSameOrPositive, ySameOrPositive :: Word8
onCurvePoint = 0x01
xShortVector = 0x02
yShortVector = 0x04
repeatFlag = 0x08
xSameOrPositive = 0x10
ySameOrPositive = 0x20

arg1And2AreWords, argsAreXYValues, weHaveAScale, moreComponents, weHaveAnXAndYScale, weHaveATwoByTwo, scaledComponentOffset, unscaledComponentOffset :: Word16
arg1And2AreWords = 0x0001
argsAreXYValues = 0x0002
weHaveAScale = 0x0008
moreComponents = 0x0020
weHaveAnXAndYScale = 0x0040
weHaveATwoByTwo = 0x0080
scaledComponentOffset = 0x0800
unscaledComponentOffset = 0x1000
