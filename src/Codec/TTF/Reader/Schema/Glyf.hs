-- Generated with: runhaskell utils/Schema.hs
module Codec.TTF.Reader.Schema.Glyf where

import Codec.TTF.Reader.Common

data GlyphHeader
instance StaticSize GlyphHeader where sizeOf = 10
instance StaticOffset "numberOfContours" GlyphHeader Int16 where offsetTo = 0
instance StaticOffset "xMin" GlyphHeader Int16 where offsetTo = 2
instance StaticOffset "yMin" GlyphHeader Int16 where offsetTo = 4
instance StaticOffset "xMax" GlyphHeader Int16 where offsetTo = 6
instance StaticOffset "yMax" GlyphHeader Int16 where offsetTo = 8

data ContourEndPoint
instance StaticSize ContourEndPoint where sizeOf = 2
instance StaticOffset "endPtOfContour" ContourEndPoint Word16 where offsetTo = 0

data InstructionLength
instance StaticSize InstructionLength where sizeOf = 2
instance StaticOffset "instructionLength" InstructionLength Word16 where offsetTo = 0

data SimpleGlyphFlag
instance StaticSize SimpleGlyphFlag where sizeOf = 1
instance StaticOffset "flag" SimpleGlyphFlag Word8 where offsetTo = 0

data SimpleGlyphFlagRepeat
instance StaticSize SimpleGlyphFlagRepeat where sizeOf = 2
instance StaticOffset "flag" SimpleGlyphFlagRepeat Word8 where offsetTo = 0
instance StaticOffset "repeatCount" SimpleGlyphFlagRepeat Word8 where offsetTo = 1

data ComponentHeader
instance StaticSize ComponentHeader where sizeOf = 4
instance StaticOffset "flags" ComponentHeader Word16 where offsetTo = 0
instance StaticOffset "glyphIndex" ComponentHeader Word16 where offsetTo = 2

data ComponentOffsetWords
instance StaticSize ComponentOffsetWords where sizeOf = 4
instance StaticOffset "dx" ComponentOffsetWords Int16 where offsetTo = 0
instance StaticOffset "dy" ComponentOffsetWords Int16 where offsetTo = 2

data ComponentOffsetBytes
instance StaticSize ComponentOffsetBytes where sizeOf = 2
instance StaticOffset "dx" ComponentOffsetBytes Int8 where offsetTo = 0
instance StaticOffset "dy" ComponentOffsetBytes Int8 where offsetTo = 1

data ComponentAnchorWords
instance StaticSize ComponentAnchorWords where sizeOf = 4
instance StaticOffset "parentPoint" ComponentAnchorWords Word16 where offsetTo = 0
instance StaticOffset "childPoint" ComponentAnchorWords Word16 where offsetTo = 2

data ComponentAnchorBytes
instance StaticSize ComponentAnchorBytes where sizeOf = 2
instance StaticOffset "parentPoint" ComponentAnchorBytes Word8 where offsetTo = 0
instance StaticOffset "childPoint" ComponentAnchorBytes Word8 where offsetTo = 1

data ComponentScale
instance StaticSize ComponentScale where sizeOf = 2
-- | fixed-point number (2.14)
instance StaticOffset "scale" ComponentScale Int16 where offsetTo = 0

data ComponentXYScale
instance StaticSize ComponentXYScale where sizeOf = 4
-- | fixed-point number (2.14)
instance StaticOffset "xScale" ComponentXYScale Int16 where offsetTo = 0
-- | fixed-point number (2.14)
instance StaticOffset "yScale" ComponentXYScale Int16 where offsetTo = 2

data ComponentTwoByTwo
instance StaticSize ComponentTwoByTwo where sizeOf = 8
-- | fixed-point number (2.14)
instance StaticOffset "xScale" ComponentTwoByTwo Int16 where offsetTo = 0
-- | fixed-point number (2.14)
instance StaticOffset "scale01" ComponentTwoByTwo Int16 where offsetTo = 2
-- | fixed-point number (2.14)
instance StaticOffset "scale10" ComponentTwoByTwo Int16 where offsetTo = 4
-- | fixed-point number (2.14)
instance StaticOffset "yScale" ComponentTwoByTwo Int16 where offsetTo = 6