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
import Data.Foldable (toList)
import qualified Data.List as List
import Data.Sequence (Seq, (><))
import qualified Data.Sequence as Seq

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

data Budget =
  MkBudget {
    points :: Int,
    components :: Int
  }

data Resolved = MkResolved Budget [[OutlinePoint]]

data Assembly = MkAssembly Budget (Seq [OutlinePoint]) (Seq Point)

readGlyphOutline :: Loca -> ByteString -> GlyphId -> Maybe [[OutlinePoint]]
readGlyphOutline loca bs glyphId =
  outline <$> readGlyph loca bs glyphId
  where
    outline glyph =
      case resolve maxComponentDepth outlineBudget glyph of
        MkResolved _ contours -> contours

    resolve :: Int -> Budget -> Glyph -> Resolved
    resolve depth budget glyph =
      case glyph of
        EmptyGlyph -> MkResolved budget []
        SimpleGlyph _ contours ->
          MkResolved
            (spendPoints (sum (map length contours)) budget)
            (map (map fromContourPoint) contours)
        CompositeGlyph _ components
          | depth <= 0 -> throw MalformedTTF
          | otherwise ->
              case List.foldl' (addComponent depth) (MkAssembly budget Seq.empty Seq.empty) components of
                MkAssembly budget' contours _ -> MkResolved budget' (toList contours)

    addComponent :: Int -> Assembly -> GlyphComponent -> Assembly
    addComponent depth (MkAssembly budget contours assembled) component =
      MkAssembly
        budget'
        (contours >< Seq.fromList placed)
        (assembled >< pointSeq placed)
      where
        MkResolved budget' child =
          case readGlyph loca bs component.glyphId of
            Nothing -> throw MalformedTTF
            Just glyph -> resolve (depth - 1) (spendComponent budget) glyph

        t = component.transform
        transformed = map (map (applyTransform t)) child
        placed = map (map (translate dx dy)) transformed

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
                parentPoint = pointAt assembled parentIndex
                childPoint = pointAt (pointSeq transformed) childIndex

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

pointSeq :: [[OutlinePoint]] -> Seq Point
pointSeq contours = Seq.fromList (map (.point) (concat contours))

pointAt :: Seq Point -> Int -> Point
pointAt pts i =
  case Seq.lookup i pts of
    Just p -> p
    Nothing -> throw MalformedTTF

spendPoints :: Int -> Budget -> Budget
spendPoints n budget =
  if n > budget.points then
    throw MalformedTTF
  else
    budget { points = budget.points - n }

spendComponent :: Budget -> Budget
spendComponent budget =
  if budget.components <= 0 then
    throw MalformedTTF
  else
    budget { components = budget.components - 1 }

midpoint :: Point -> Point -> Point
midpoint a b = MkPoint ((a.x + b.x) / 2) ((a.y + b.y) / 2)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

maxComponentDepth :: Int
maxComponentDepth = 32

outlineBudget :: Budget
outlineBudget =
  MkBudget {
    points = uint16Range,
    components = uint16Range
  }

uint16Range :: Int
uint16Range = 65536
