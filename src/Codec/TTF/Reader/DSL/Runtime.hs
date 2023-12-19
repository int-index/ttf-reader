{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

module Codec.TTF.Reader.DSL.Runtime where

import Codec.TTF.Reader.Common
import Data.Primitive.Array
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BS
import Control.Monad.ST
import Data.Primitive.PrimArray
import Data.Primitive.Types (Prim)
import Control.Monad
import GHC.Exts hiding (One)
import GHC.ForeignPtr (withForeignPtr)
import GHC.ST (ST(ST))
import Control.Exception.Base
import GHC.IO

data PState = MkPState (# Addr#, Int# #)

type S = (# Addr#, Int#, State# RealWorld #)
newtype P a = MkP ( S -> (# S, a #))
  deriving Functor

instance Applicative P where
  pure a = MkP \s -> (# s, a #)
  (<*>) = ap

instance Monad P where
  MkP p >>= f = MkP \s ->
    let !(# s1, !a #) = p s
        MkP p1 = f a
        in p1 s1

runP :: P a -> BS.ByteString -> a
runP (MkP p) (BS.BS fptr (I# length_)) = unsafePerformIO $ withForeignPtr fptr
  \ (Ptr addr) -> IO \s ->
  let !(# (# _, _, s1 #), res #) = p (# addr, length_, s #) in (# s1, res #)

pModify :: ( (# Addr#, Int# #) -> (# Addr#, Int# #)) -> P ()
pModify f = MkP \(# addr, len, s #) ->
  let !(# addr1, len1 #) = f (# addr, len #) in (# (# addr1, len1, s #), () #)

stToP :: ST RealWorld a -> P a
stToP (ST s) = MkP \(#addr, len, st1 #) ->
  case s st1 of
    (# st2, res #) ->  (# (#addr, len, st2 #), res #)

pCheckSize :: Int -> P ()
pCheckSize (I# size) = MkP \s@(# addr, len, st #) ->
  case size ># len of
    0# -> (# s, () #)
    _ -> case raiseIO# (toException MalformedTTF) st of
      (# st1, b #) -> (# (# addr, len, st1 #), b #)

pInputLen :: P Int
pInputLen = MkP \s@(# _, len, _ #) -> (# s, I# len #)

pGetCheckpoint :: P PState
pGetCheckpoint = MkP \s@(# addr, len, _ #) -> (# s, MkPState (# addr, len #) #)

pFromCheckpoint :: PState -> P a -> P a
pFromCheckpoint new action = do
  curr <- pGetCheckpoint
  put_ new *> action <* put_ curr
  where
    put_ (MkPState st) = pModify (\ _ -> st)

pOne :: Int -> P (Maybe a) -> P a
pOne iterations p = go 0 where
  go n | n < iterations = do
    p Prelude.>>= \case
      Just a -> pure a
      Nothing -> go (n + 1)
  go _ = error "pOne"

pAllArray :: Int -> P a -> P (Array a)
pAllArray len p = do
  arr <- stToP $ newArray len (error "pAll")
  forIndices len \i -> do
    res <- p
    stToP $ writeArray arr i res
  stToP $ unsafeFreezeArray arr

pAllPrimArray :: Prim a => Int -> P a -> P (PrimArray a)
pAllPrimArray len p =  do
  arr <- stToP $ newPrimArray len
  forIndices len \i -> do
    res <- p
    stToP $ writePrimArray arr i res
  stToP $ unsafeFreezePrimArray arr

pAdjustLen :: Int -> P ()
pAdjustLen (I# len) = pModify (\(# addr, size #) -> (# plusAddr# addr len, size -# len #) )

pGetWord16 :: P Word
pGetWord16 = MkP \(# addr, len, st #) ->
  let !(# st1, res #) = readAddr addr 0# st
    in (# (# plusAddr# addr size, len -# size, st1 #), ctor (bswap res) #)
  where
    size = 2#
    bswap x = byteSwap16# (word16ToWord# x)
    ctor = W#
    readAddr = readWord16OffAddr#

pGetWord32 :: P Word
pGetWord32 = MkP \(# addr, len, st #) ->
  let !(# st1, res #) = readAddr addr 0# st
    in (# (# plusAddr# addr size, len -# size, st1 #), ctor (bswap res) #)
  where
    size = 4#
    bswap x = byteSwap32# (word32ToWord# x)
    ctor = W#
    readAddr = readWord32OffAddr#

pGetInt16 :: P Int
pGetInt16 = fromIntegral <$> pGetWord16

pForAA :: Array a -> (a -> P b) -> P (Array b)
pForAA vec lam = do
  let len = sizeofArray vec
  arr <- stToP $ newArray len (error "pFor")
  forIndices len \i -> do
    res <- lam (indexArray vec i)
    stToP $ writeArray arr i res
  stToP $ unsafeFreezeArray arr

pForPP :: (Prim a, Prim b) => PrimArray a -> (a -> P b) -> P (PrimArray b)
pForPP vec lam = do
  let len = sizeofPrimArray vec
  arr <- stToP $ newPrimArray len
  forIndices len \i -> do
    res <- lam (indexPrimArray vec i)
    stToP $ writePrimArray arr i res
  stToP $ unsafeFreezePrimArray arr

pForAP :: Prim b => Array a -> (a -> P b) -> P (PrimArray b)
pForAP vec lam = do
  let len = sizeofArray vec
  arr <- stToP $ newPrimArray len
  forIndices len \i -> do
    res <- lam (indexArray vec i)
    stToP $ writePrimArray arr i res
  stToP $ unsafeFreezePrimArray arr

pForPA :: Prim a => PrimArray a -> (a -> P b) -> P (Array b)
pForPA vec lam = do
  let len = sizeofPrimArray vec
  arr <- stToP $ newArray len (error "pFor")
  forIndices len \i -> do
    res <- lam (indexPrimArray vec i)
    stToP $ writeArray arr i res
  stToP $ unsafeFreezeArray arr
