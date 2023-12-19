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

module Codec.TTF.Reader.DSL.Ast where

import Codec.TTF.Reader.Common
import Data.Primitive.Array
import Language.Haskell.TH.Syntax hiding (Prim)
import Data.Primitive.PrimArray
import GHC.Records
import GHC.TypeLits
import Data.Proxy

newtype Ix a = MkIx Int
  deriving newtype (Num, Show, Eq)

unIx :: Ix a -> N
unIx (MkIx n) = n

instance (KnownSymbol fld, HasField fld a b) => HasField fld (Ix a) (RawAst b) where
  getField ix = RPure (VarE 'getField `AppTypeE` LitT (StrTyLit fldStr)) `RApp` ix
    where fldStr = symbolVal (Proxy @fld)

data Checkpoint

data LoopAction a where
  Next :: LoopAction a
  Accept :: Ix a -> LoopAction a
  deriving Show

data NormalizedApp a where
  NAHead :: Exp -> NormalizedApp a
  NAApp :: NormalizedApp (a -> b) -> (Ix a) -> NormalizedApp b

deriving instance Show (NormalizedApp a)

type N = Int

data Pass = Raw | Normalised | Checked

type RawAst = Ast Raw

data Ast (p :: Pass) a where
  -- Raw operations
  RBind :: RawAst a -> (Ix a -> RawAst b) -> RawAst b
  RFor :: (KnownVec a vec, KnownVec b vec') => Ix (vec a) -> (Ix a -> RawAst b) -> RawAst (vec' b)
  RPure :: Exp -> RawAst a
  RApp :: RawAst (a -> b) -> Ix a -> RawAst b

  -- Pass independent operations
  Let :: Ix a -> Ast p a -> Ast p b -> Ast p b
  For :: (KnownVec a vec, KnownVec b vec') => (Ix (vec a)) -> (Ix a) -> Ast p b -> Ast p (vec' b)
  App :: NormalizedApp a -> Ast p a
  JustIx :: Ix a -> Ast p a
  Case :: Ix a -> [(Pat, Ast p b)] -> Ast p b
  GetCheckpoint :: Ast p Checkpoint
  ThrowUnsupportedTTF :: Ast p a
  FromCheckpoint :: Ix Checkpoint -> Ast p a -> Ast p a
  ApplyLoopAction :: LoopAction a -> Ast p (LoopAction a)
  One :: Ix Int -> Ast p (LoopAction a) -> Ast p a
  All :: KnownVec a vec => Ix Int -> Ast p a -> Ast p (vec a)
  AdjustLen :: Ix Int -> Ast p a -> Ast p a
  SkipConst :: Int -> Ast p a -> Ast p a
  GetItem :: PrimitiveItem a -> Ast p a
  InputLen :: Ast p Int
  Debug :: Show a => String -> Ast p a -> Ast p a
  Id :: Ix a -> Ast p a

  -- Check operations
  SizeCheck :: SizeCheckDescr -> Ast Checked a -> Ast Checked a

deriving instance Show (Ast Normalised a)
deriving instance Show (Ast Checked a)

data VecType vec where
  PrimVec :: VecType PrimArray
  BoxedVec :: VecType Array

deriving instance Show (VecType vec)

data SomeVecType where
  MkSVecType :: VecType vec -> SomeVecType

deriving instance Show SomeVecType
instance Eq SomeVecType where
  MkSVecType PrimVec == MkSVecType PrimVec = True
  MkSVecType BoxedVec == MkSVecType BoxedVec = True
  MkSVecType PrimVec == MkSVecType BoxedVec = False
  MkSVecType BoxedVec == MkSVecType PrimVec = False

instance Ord SomeVecType where
  compare (MkSVecType v1) (MkSVecType v2) = case (v1, v2) of
    (PrimVec, PrimVec) -> EQ
    (BoxedVec, BoxedVec) -> EQ
    (BoxedVec, PrimVec) -> GT
    (PrimVec, BoxedVec) -> LT

class KnownVec elem vec where
  knownVec :: VecType vec

instance KnownVec a Array where
  knownVec = BoxedVec

instance KnownVec Word16 PrimArray where
  knownVec = PrimVec

instance KnownVec Int PrimArray where
  knownVec = PrimVec

data PrimitiveItem a where
  PIWord16 :: PrimitiveItem Word
  PIWord32 :: PrimitiveItem Word
  PIInt16 :: PrimitiveItem Int

deriving instance Show (PrimitiveItem a)

data SizeCheckDescr
  = Constant Int
  | Ref N
  | SizeOf SomeVecType N
  | Sum [SizeCheckDescr]
  | Mult SizeCheckDescr SizeCheckDescr
  deriving (Show, Eq, Ord)

instance Semigroup SizeCheckDescr where
  Sum xs <> Sum ys = sumWithConstants (xs <> ys)
  Sum xs <> y = sumWithConstants (y : xs)
  x <> Sum ys = sumWithConstants (x : ys)
  x <> y = sumWithConstants [x, y]

sumWithConstants :: [SizeCheckDescr] -> SizeCheckDescr
sumWithConstants = sum_ . go 0 where
  go x [] = ([], x)
  go x (Constant y : ys) = go (x + y) ys
  go x (Sum xs : ys) = let
    (xs', c) = go 0 xs
    in xs' `conc` go (c + x) ys
  go x (y : ys) = y `cons` go x ys

  cons x (xs, c) = (x : xs, c)
  conc xs (ys, c) = (xs ++ ys, c)

  sum_ ([], c) = Constant c
  sum_ (xs, c) = Sum (Constant c : xs)

instance Monoid SizeCheckDescr where
  mempty = Constant 0
