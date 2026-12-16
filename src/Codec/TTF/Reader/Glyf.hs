module Codec.TTF.Reader.Glyf
  ( Glyph(..),
    GlyphBounds(..),
    Contours,
    ContourPoint(..),
    GlyphComponent(..),
    ComponentPlacement(..),
    ComponentTransform(..),
    identityTransform,
    readGlyph,
  ) where

import Data.Bits
import Control.Exception
import Data.ByteString (ByteString)
import qualified Data.ByteString.Unsafe as BS.U
import Data.Primitive.PrimArray
import Control.Monad.ST
import Control.DeepSeq
import Data.Functor.Classes
import Data.Foldable (for_)
import GHC.IsList

import Codec.TTF.Reader.Common
import Codec.TTF.Reader.CMap (GlyphId)
import Codec.TTF.Reader.Loca (Loca, lookupGlyphRange)
import qualified Codec.TTF.Reader.Schema.Glyf as S

-- | Glyph Data
data Glyph =
    EmptyGlyph
  | SimpleGlyph GlyphBounds Contours
  | CompositeGlyph GlyphBounds [GlyphComponent]
  deriving (Eq, Show)

instance NFData Glyph where
  rnf EmptyGlyph = ()
  rnf (SimpleGlyph a b) = rnf a `seq` rnf b
  rnf (CompositeGlyph a b) = rnf a `seq` rnf b

data GlyphBounds =
  MkGlyphBounds {
    xMin :: Int,
    yMin :: Int,
    xMax :: Int,
    yMax :: Int
  }
  deriving (Eq, Show)

instance NFData GlyphBounds where
  rnf (MkGlyphBounds a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

-- | The contours of a simple glyph
data Contours =
  MkContours
    (PrimArray Int)   -- endPoints  (length = number of contours, elements in ascending order)
    (PrimArray Int)   -- xs         (length = number of points, absolute coordinates)
    (PrimArray Int)   -- ys         (length = number of points, absolute coordinates)
    (PrimArray Int)   -- onCurves   (length = number of points, 1=on-curve, 0=off-curve)
  deriving Eq

data ContourPoint =
  MkContourPoint {
    x :: Int,
    y :: Int,
    onCurve :: Bool
  }
  deriving (Eq, Show)

instance NFData ContourPoint where
  rnf (MkContourPoint a b c) = rnf a `seq` rnf b `seq` rnf c

contoursToList :: Contours -> [[ContourPoint]]
contoursToList (MkContours endPoints xs ys onCurves) =
  [
    [
      MkContourPoint {
        x = indexPrimArray xs j,
        y = indexPrimArray ys j,
        onCurve = indexPrimArray onCurves j /= 0
      }
      | j <- [start .. end]
    ]
    | i <- [0 .. numberOfContours - 1],
      let start = if i == 0 then 0 else indexPrimArray endPoints (i-1) + 1
          end   = indexPrimArray endPoints i
  ]
  where
    numberOfContours = sizeofPrimArray endPoints

contoursFromList :: [[ContourPoint]] -> Contours
contoursFromList contours =
  createContours numberOfContours numPoints \buf_endPoints buf_xs buf_ys buf_onCurves -> do
    for_ (zip [0..] endPoints) \(i, endPoint) ->
      writePrimArray buf_endPoints i endPoint
    for_ (zip [0..] (concat contours)) \(j, point) -> do
      writePrimArray buf_xs j point.x
      writePrimArray buf_ys j point.y
      writePrimArray buf_onCurves j (if point.onCurve then 1 else 0)
  where
    numberOfContours = length contours
    endPoints = map (subtract 1) (drop 1 (scanl (+) 0 (map length contours)))
    numPoints = sum (map length contours)

instance NFData Contours where
  rnf (MkContours a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

instance IsList Contours where
  type Item Contours = [ContourPoint]
  toList = contoursToList
  fromList = contoursFromList

instance Show Contours where
  showsPrec =
    showsUnaryWith
      (\p contours -> showsPrec p (toList contours))
      "fromList"

createContours ::
  Int ->      -- numberOfContours
  Int ->      -- numPoints
  ( forall s.
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    MutablePrimArray s Int ->
    ST s ()
  ) -> Contours
createContours numberOfContours numPoints cont =
  runST do
    buf_endPoints <- newPrimArray numberOfContours
    buf_xs        <- newPrimArray numPoints
    buf_ys        <- newPrimArray numPoints
    buf_onCurves  <- newPrimArray numPoints
    cont buf_endPoints buf_xs buf_ys buf_onCurves
    endPoints <- unsafeFreezePrimArray buf_endPoints
    xs        <- unsafeFreezePrimArray buf_xs
    ys        <- unsafeFreezePrimArray buf_ys
    onCurves  <- unsafeFreezePrimArray buf_onCurves
    return (MkContours endPoints xs ys onCurves)

data GlyphComponent =
  MkGlyphComponent {
    glyphId :: GlyphId,
    placement :: ComponentPlacement,
    transform :: ComponentTransform,
    scaledOffset :: Bool    -- whether the offset is scaled by the transform
  }
  deriving (Eq, Show)

instance NFData GlyphComponent where
  rnf (MkGlyphComponent a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

data ComponentPlacement =
    ComponentOffset Int Int   -- dx, dy
  | ComponentAnchor Int Int   -- parent point number, child point number
  deriving (Eq, Show)

instance NFData ComponentPlacement where
  rnf (ComponentOffset a b) = rnf a `seq` rnf b
  rnf (ComponentAnchor a b) = rnf a `seq` rnf b

-- Maps a point (x, y) of the component to (xx*x + xy*y, yx*x + yy*y).
data ComponentTransform =
  MkComponentTransform {
    xx :: Double,
    xy :: Double,
    yx :: Double,
    yy :: Double
  }
  deriving (Eq, Show)

instance NFData ComponentTransform where
  rnf (MkComponentTransform a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

identityTransform :: ComponentTransform
identityTransform = MkComponentTransform 1 0 0 1

-- | Read a glyph from the 'glyf' table. Returns Nothing if the glyph id
-- is out of range.
readGlyph :: Loca -> ByteString -> GlyphId -> Maybe Glyph
readGlyph loca bs glyphId =
  case lookupGlyphRange loca glyphId of
    Nothing -> Nothing
    Just (_, 0) -> Just EmptyGlyph
    Just (offset, len) ->
      Just $ readGlyphData $
        BS.U.unsafeTake len $
        BS.U.unsafeDrop offset $
        expectMinLength (offset + len) bs

readGlyphData :: ByteString -> Glyph
readGlyphData bs =
  case compare numberOfContours 0 of
    GT -> SimpleGlyph bounds (readSimpleGlyph numberOfContours bs_at_glyphData)
    EQ -> SimpleGlyph bounds (fromList [])  -- nothing to read, not even instructionLength
    LT -> CompositeGlyph bounds (readCompositeGlyph bs_at_glyphData)
  where
    bs_at_glyphHeader = expectRecord @S.GlyphHeader bs
    bs_at_glyphData = atEnd bs_at_glyphHeader
    numberOfContours = int16_to_int bs_at_glyphHeader.numberOfContours
    bounds =
      MkGlyphBounds {
        xMin = int16_to_int bs_at_glyphHeader.xMin,
        yMin = int16_to_int bs_at_glyphHeader.yMin,
        xMax = int16_to_int bs_at_glyphHeader.xMax,
        yMax = int16_to_int bs_at_glyphHeader.yMax
      }

readSimpleGlyph :: Int -> ByteString -> Contours
readSimpleGlyph numberOfContours bs =
  if endPointsAscending then
    createContours numberOfContours numPoints \buf_endPoints buf_xs buf_ys buf_onCurves -> do
      forIndices numberOfContours \i ->
        writePrimArray buf_endPoints i (endPointAt i)
      writeCoordinates xShortVector xIsSameOrPositive flags bs_at_xCoordinates buf_xs
      writeCoordinates yShortVector yIsSameOrPositive flags bs_at_yCoordinates buf_ys
      forIndices numPoints \i -> do
        let onCurve = indexPrimArray flags i .&. onCurvePoint /= 0
        writePrimArray buf_onCurves i (if onCurve then 1 else 0)
  else
    throw MalformedTTF
  where
    bs_at_endPoints =
      expectMinLength (sizeOfArr @S.ContourEndPoint numberOfContours) bs
    endPointAt i =
      word16_to_int (unsafeDropTo @S.ContourEndPoint i bs_at_endPoints).endPtOfContour
    endPointsAscending =
      and [ endPointAt (i-1) < endPointAt i | i <- [1 .. numberOfContours - 1] ]
    numPoints = endPointAt (numberOfContours - 1) + 1

    bs_at_instructionLength =
      expectRecordAtOffset @S.InstructionLength
        (sizeOfArr @S.ContourEndPoint numberOfContours) bs
    instructionLength = word16_to_int bs_at_instructionLength.instructionLength
    bs_at_instructions =
      expectMinLength instructionLength $
      atEnd bs_at_instructionLength
    bs_at_flags = BS.U.unsafeDrop instructionLength bs_at_instructions

    (flags, flagsSize) = readFlags numPoints bs_at_flags

    -- The flags determine how many bytes the coordinates occupy,
    -- so we check the length once and then read without bounds checks.
    xCoordinatesSize = coordinatesSize xShortVector xIsSameOrPositive flags
    yCoordinatesSize = coordinatesSize yShortVector yIsSameOrPositive flags
    bs_at_xCoordinates =
      expectMinLength (xCoordinatesSize + yCoordinatesSize) $
      BS.U.unsafeDrop flagsSize bs_at_flags
    bs_at_yCoordinates = BS.U.unsafeDrop xCoordinatesSize bs_at_xCoordinates

-- Returns the flags (length = numPoints) and the number of bytes they occupy.
readFlags :: Int -> ByteString -> (PrimArray Word8, Int)
readFlags numPoints bs =
  runST do
    buf_flags <- newPrimArray numPoints
    let read_flags i offset
          | i >= numPoints = return offset
          | flag .&. repeatFlag /= 0 =
              let bs_at_flagRepeat = expectRecordAtOffset @S.SimpleGlyphFlagRepeat offset bs
                  count = 1 + word8_to_int bs_at_flagRepeat.repeatCount
              in
              if i + count > numPoints then
                throw MalformedTTF
              else do
                setPrimArray buf_flags i count flag
                read_flags (i + count) (offset + sizeOf @S.SimpleGlyphFlagRepeat)
          | otherwise = do
              writePrimArray buf_flags i flag
              read_flags (i + 1) (offset + sizeOf @S.SimpleGlyphFlag)
          where
            flag = (expectRecordAtOffset @S.SimpleGlyphFlag offset bs).flag
    flagsSize <- read_flags 0 0
    flags <- unsafeFreezePrimArray buf_flags
    return (flags, flagsSize)

-- The number of bytes occupied by the x or y coordinates.
coordinatesSize :: Word8 -> Word8 -> PrimArray Word8 -> Int
coordinatesSize isShortVector isSameOrPositive =
  foldlPrimArray' (\size flag -> size + coordinateSize flag) 0
  where
    coordinateSize flag
      | flag .&. isShortVector    /= 0 = 1   -- uint8
      | flag .&. isSameOrPositive /= 0 = 0   -- same as the previous coordinate
      | otherwise                      = 2   -- int16

-- Safety condition: the ByteString must contain at least
-- (coordinatesSize isShortVector isSameOrPositive flags) bytes
writeCoordinates ::
  Word8 ->
  Word8 ->
  PrimArray Word8 ->
  ByteString ->
  MutablePrimArray s Int ->
  ST s ()
writeCoordinates isShortVector isSameOrPositive flags bs buf =
  read_coordinates 0 0 0
  where
    numPoints = sizeofPrimArray flags

    -- Coordinates are stored as deltas from the previous point.
    read_coordinates i offset value
      | i >= numPoints = return ()
      | flag .&. isShortVector /= 0 = do
          let delta = word8_to_int (unsafeRead offset bs)
              value' = if flag .&. isSameOrPositive /= 0 then value + delta else value - delta
          writePrimArray buf i value'
          read_coordinates (i+1) (offset+1) value'
      | flag .&. isSameOrPositive /= 0 = do
          writePrimArray buf i value
          read_coordinates (i+1) offset value
      | otherwise = do
          let value' = value + int16_to_int (unsafeRead offset bs)
          writePrimArray buf i value'
          read_coordinates (i+1) (offset+2) value'
      where
        flag = indexPrimArray flags i

readCompositeGlyph :: ByteString -> [GlyphComponent]
readCompositeGlyph bs = read_components 0
  where
    read_components offset =
      component : if flags .&. moreComponents /= 0 then read_components offset' else []
      where
        bs_at_componentHeader = expectRecordAtOffset @S.ComponentHeader offset bs
        flags = bs_at_componentHeader.flags
        at_arguments = offset + sizeOf @S.ComponentHeader
        (placement, at_transform) = readComponentPlacement flags at_arguments bs
        (transform, offset') = readComponentTransform flags at_transform bs
        component =
          MkGlyphComponent {
            glyphId = word16_to_int bs_at_componentHeader.glyphIndex,
            placement,
            transform,
            scaledOffset =
              flags .&. scaledComponentOffset /= 0 &&
              flags .&. unscaledComponentOffset == 0
          }

-- Returns the placement and the offset right after the arguments.
readComponentPlacement :: Word16 -> Int -> ByteString -> (ComponentPlacement, Int)
readComponentPlacement flags offset bs =
  case (flags .&. argsAreXYValues /= 0, flags .&. arg1And2AreWords /= 0) of
    (True, True) ->
      ( ComponentOffset
          (int16_to_int bs_at_offsetWords.dx)
          (int16_to_int bs_at_offsetWords.dy),
        offset + sizeOf @S.ComponentOffsetWords )
    (True, False) ->
      ( ComponentOffset
          (int8_to_int bs_at_offsetBytes.dx)
          (int8_to_int bs_at_offsetBytes.dy),
        offset + sizeOf @S.ComponentOffsetBytes )
    (False, True) ->
      ( ComponentAnchor
          (word16_to_int bs_at_anchorWords.parentPoint)
          (word16_to_int bs_at_anchorWords.childPoint),
        offset + sizeOf @S.ComponentAnchorWords )
    (False, False) ->
      ( ComponentAnchor
          (word8_to_int bs_at_anchorBytes.parentPoint)
          (word8_to_int bs_at_anchorBytes.childPoint),
        offset + sizeOf @S.ComponentAnchorBytes )
  where
    bs_at_offsetWords = expectRecordAtOffset @S.ComponentOffsetWords offset bs
    bs_at_offsetBytes = expectRecordAtOffset @S.ComponentOffsetBytes offset bs
    bs_at_anchorWords = expectRecordAtOffset @S.ComponentAnchorWords offset bs
    bs_at_anchorBytes = expectRecordAtOffset @S.ComponentAnchorBytes offset bs

-- Returns the transform and the offset right after it.
readComponentTransform :: Word16 -> Int -> ByteString -> (ComponentTransform, Int)
readComponentTransform flags offset bs
  | flags .&. weHaveAScale /= 0 =
      let scale = f2dot14_to_double bs_at_scale.scale
      in
      ( MkComponentTransform { xx = scale, xy = 0, yx = 0, yy = scale },
        offset + sizeOf @S.ComponentScale )
  | flags .&. weHaveAnXAndYScale /= 0 =
      ( MkComponentTransform {
          xx = f2dot14_to_double bs_at_xyScale.xScale,
          xy = 0,
          yx = 0,
          yy = f2dot14_to_double bs_at_xyScale.yScale
        },
        offset + sizeOf @S.ComponentXYScale )
  | flags .&. weHaveATwoByTwo /= 0 =
      ( MkComponentTransform {
          xx = f2dot14_to_double bs_at_twoByTwo.xScale,
          xy = f2dot14_to_double bs_at_twoByTwo.scale10,
          yx = f2dot14_to_double bs_at_twoByTwo.scale01,
          yy = f2dot14_to_double bs_at_twoByTwo.yScale
        },
        offset + sizeOf @S.ComponentTwoByTwo )
  | otherwise =
      (identityTransform, offset)
  where
    bs_at_scale    = expectRecordAtOffset @S.ComponentScale    offset bs
    bs_at_xyScale  = expectRecordAtOffset @S.ComponentXYScale  offset bs
    bs_at_twoByTwo = expectRecordAtOffset @S.ComponentTwoByTwo offset bs

-- Simple glyph flags
onCurvePoint, xShortVector, yShortVector, repeatFlag, xIsSameOrPositive, yIsSameOrPositive :: Word8
onCurvePoint      = 0x01
xShortVector      = 0x02
yShortVector      = 0x04
repeatFlag        = 0x08
xIsSameOrPositive = 0x10
yIsSameOrPositive = 0x20

-- Composite glyph flags
arg1And2AreWords, argsAreXYValues, weHaveAScale, moreComponents, weHaveAnXAndYScale, weHaveATwoByTwo, scaledComponentOffset, unscaledComponentOffset :: Word16
arg1And2AreWords        = 0x0001
argsAreXYValues         = 0x0002
weHaveAScale            = 0x0008
moreComponents          = 0x0020
weHaveAnXAndYScale      = 0x0040
weHaveATwoByTwo         = 0x0080
scaledComponentOffset   = 0x0800
unscaledComponentOffset = 0x1000
