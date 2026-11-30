module Codec.TTF.Reader.Outline
  ( Point(..),
    OutlinePoint(..),
    Segment(..),
    readGlyphOutline,
    contourSegments,
  ) where

import Control.DeepSeq (NFData(..), rwhnf)
import Control.Exception (throw)
import Data.ByteString (ByteString)
import qualified Data.List as List

import Codec.TTF.Reader.CMap (GlyphId)
import Codec.TTF.Reader.Common
import Codec.TTF.Reader.Glyf
import Codec.TTF.Reader.Loca (Loca)

data Point =
  MkPoint {
    x :: Double,
    y :: Double
  }
  deriving (Eq, Show)

instance NFData Point where
  rnf = rwhnf

data OutlinePoint =
  MkOutlinePoint {
    point :: Point,
    onCurve :: Bool
  }
  deriving (Eq, Show)

instance NFData OutlinePoint where
  rnf = rwhnf

data Segment =
    LineSegment Point Point
  | QuadraticSegment Point Point Point
  deriving (Eq, Show)

instance NFData Segment where
  rnf = rwhnf

readGlyphOutline :: Loca -> ByteString -> GlyphId -> Maybe [[OutlinePoint]]
readGlyphOutline loca bs glyphId =
  resolve maxComponentDepth <$> readGlyph loca bs glyphId
  where
    resolve :: Int -> Glyph -> [[OutlinePoint]]
    resolve depth glyph =
      case glyph of
        EmptyGlyph -> []
        SimpleGlyph _ contours -> map (map fromContourPoint) contours
        CompositeGlyph _ components
          | depth <= 0 -> throw MalformedTTF
          | otherwise -> List.foldl' (addComponent depth) [] components

    addComponent :: Int -> [[OutlinePoint]] -> GlyphComponent -> [[OutlinePoint]]
    addComponent depth acc component =
      acc ++ map (map (translate dx dy)) transformed
      where
        child =
          case readGlyph loca bs component.glyphId of
            Nothing -> throw MalformedTTF
            Just glyph -> resolve (depth - 1) glyph

        t = component.transform
        transformed = map (map (applyTransform t)) child

        (dx, dy) =
          case component.placement of
            ComponentOffset ox oy
              | component.scaledOffset ->
                  (fromIntegral ox * hypot t.xx t.xy, fromIntegral oy * hypot t.yy t.yx)
              | otherwise ->
                  (fromIntegral ox, fromIntegral oy)
            ComponentAnchor parentIndex childIndex ->
              (parentPoint.x - childPoint.x, parentPoint.y - childPoint.y)
              where
                parentPoint = pointAt (concat acc) parentIndex
                childPoint = pointAt (concat transformed) childIndex

contourSegments :: [OutlinePoint] -> [Segment]
contourSegments points =
  case break (.onCurve) expanded of
    (_, []) -> []
    (before, start : after) -> walk start.point Nothing (after ++ before ++ [start])
  where
    expanded =
      case points of
        [] -> []
        _ -> concat (zipWith withImplied points (drop 1 (cycle points)))

    withImplied p q
      | not p.onCurve && not q.onCurve = [p, MkOutlinePoint (midpoint p.point q.point) True]
      | otherwise = [p]

    walk :: Point -> Maybe Point -> [OutlinePoint] -> [Segment]
    walk current control remaining =
      case remaining of
        [] -> []
        next : rest
          | not next.onCurve -> walk current (Just next.point) rest
          | otherwise ->
              case control of
                Just c -> QuadraticSegment current c next.point : walk next.point Nothing rest
                Nothing
                  | current == next.point -> walk next.point Nothing rest
                  | otherwise -> LineSegment current next.point : walk next.point Nothing rest

fromContourPoint :: ContourPoint -> OutlinePoint
fromContourPoint p = MkOutlinePoint (MkPoint (fromIntegral p.x) (fromIntegral p.y)) p.onCurve

applyTransform :: ComponentTransform -> OutlinePoint -> OutlinePoint
applyTransform t p =
  p {
    point = MkPoint (t.xx * px + t.xy * py) (t.yx * px + t.yy * py)
  }
  where
    px = p.point.x
    py = p.point.y

translate :: Double -> Double -> OutlinePoint -> OutlinePoint
translate dx dy p = p { point = MkPoint (p.point.x + dx) (p.point.y + dy) }

pointAt :: [OutlinePoint] -> Int -> Point
pointAt pts i =
  case drop i pts of
    p : _ | i >= 0 -> p.point
    _ -> throw MalformedTTF

midpoint :: Point -> Point -> Point
midpoint a b = MkPoint ((a.x + b.x) / 2) ((a.y + b.y) / 2)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

maxComponentDepth :: Int
maxComponentDepth = 32
