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

data ComponentHeader
instance StaticSize ComponentHeader where sizeOf = 4
instance StaticOffset "flags" ComponentHeader Word16 where offsetTo = 0
instance StaticOffset "glyphIndex" ComponentHeader Word16 where offsetTo = 2