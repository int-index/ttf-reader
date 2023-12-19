{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-do-bind -ddump-simpl -ddump-to-file #-}
module Codec.TTF.Reader.CMap
  ( CMap,
    GlyphId,
    Int(NoGlyphId),
    lookupGlyphId,
    readCMap,
  ) where

import Control.Exception
import Data.ByteString (ByteString)
import Data.Primitive.PrimArray
import qualified Data.Char as Char

import Codec.TTF.Reader.Common
import Codec.TTF.Reader.DSL qualified as DSL
import Codec.TTF.Reader.Description.CMap

type GlyphId = Int

pattern NoGlyphId :: GlyphId   -- .notdef
pattern NoGlyphId = 0

lookupGlyphId :: CMap -> Char -> GlyphId
lookupGlyphId (MkCMapFormat4 endCodes startCodes idDeltas idRangeOffsets glyphIdArray) c =
  if codepoint < modulus then
    find_segment NoGlyphId with_segment 0 segCount
  else
    NoGlyphId  -- not supported by format 4
  where
    modulus = 65536   -- 2^16

    segCount  = sizeofPrimArray endCodes
    codepoint = Char.ord c

    -- Find the index of the first endCode such that endCode >= codepoint.
    find_segment ::
      r ->           -- default value if the search fails
      (Int -> r)  -> -- continuation if the search succeeds
      Int ->    -- lower bound for the binary search (inclusive)
      Int ->    -- upper bound for the binary search (not inclusive)
      r
    find_segment def cont lower upper =
      if lower < upper then
        let
          i = (lower + upper) `div` 2   -- the middle of the search range
          endCode = indexPrimArray endCodes i
        in
          if endCode >= codepoint then
            -- the endCode is good, but what if there is a smaller one?
            -- continue the search to the left but update the fallback to this endCode
            find_segment (cont i) cont lower i
          else
            -- the endCode is too low, continue the search to the right
            find_segment def cont (i + 1) upper
      else
        def

    with_segment :: Int -> GlyphId
    with_segment i =
      if startCode <= codepoint then
        let
          idRangeOffset = indexPrimArray idRangeOffsets i
          idDelta       = indexPrimArray idDeltas       i
        in
          if i == (segCount - 1) && startCode == 0xffff then
            -- the last segment must map 0xffff to the missing glyph according
            -- to the spec, but not all fonts follow the spec, so we must add
            -- a special case
            NoGlyphId
          else if idRangeOffset == 0 then
            (codepoint + idDelta) `rem` modulus
          else
            let
              -- See Note [Mad idRangeOffset arithmetic]
              idRangeIndex  = idRangeOffset `div` 2
              skip          = sizeofPrimArray idRangeOffsets - i
              idRangeIndex0 = idRangeIndex - skip
              localIndex    = codepoint - startCode
              glyphIdIndex  = idRangeIndex0 + localIndex
              inBounds      = glyphIdIndex >= 0 && glyphIdIndex < sizeofPrimArray glyphIdArray
              glyphId
                | inBounds  = indexPrimArray glyphIdArray glyphIdIndex
                | otherwise = throw MalformedTTF
            in
              if glyphId == 0 then
                NoGlyphId
              else
                (glyphId + idDelta) `rem` modulus
      else
        NoGlyphId
      where
        startCode = indexPrimArray startCodes i

{- Note [Mad idRangeOffset arithmetic]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
idRangeOffset is a complete clusterfuck of a value, so let's
undo some of the torturous transformations that were applied to
it before saving it into the file.

1. Divide it by 2, because it is a byte offset and we want an array index.
   Our elements (both in idRangeOffsets and glyphIdArray)
   take 2 bytes in the .ttf, so that is our divisor.

   >    idRangeIndex = idRangeOffset `div` 2

2. Now the fun part. idRangeOffset assumes two things:
      a) idRangeOffsets and glyphIdArray are next to each other in memory
      b) we are indexing glyphIdArray from our current position in idRangeOffsets

    Example:

          current                          target
             ↓                               ↓
      [A, B, C, D, E]  [M, N, O, P, Q, R, S, T, U, V]
       idRangeOffsets  glyphIdArray

    Let us say that our current element is C at i=2.
    If we were indexing glyphIdArray from 0, then our target element T would be at j=7.
    But we index from our current position, so there are three remaining elements [C, D, E]
    in idRangeOffsets that separate us from glyphIdArray.

    The number of those elements is included in idRangeOffset
    (actually, their size in bytes, but we already did the
    conversion at the previous step).

    In order to get back to 0-based indexing, subtract!

    >    skip          = sizeofPrimArray idRangeOffsets - i
    >    idRangeIndex0 = idRangeIndex - skip

3. Finally, we are not mapping codepoints to glyph ids.
   We are mapping codepoint /segments/ to /ranges/ of glyph ids.

   Let us say our codepoint is 544 in the range 540..566.
   Then its index within the range is 4 (localIndex = 544 - 540).

   This index is used within the glyph id range, too.
   >    localIndex   = codepoint - startCode
   >    glyphIdIndex = idRangeIndex0 + localIndex
-}

readCMap :: ByteString -> CMap
readCMap = $$(DSL.compileDSL readCMapDSL)
