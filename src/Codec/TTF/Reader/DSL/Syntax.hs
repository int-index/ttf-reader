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

module Codec.TTF.Reader.DSL.Syntax where

import Codec.TTF.Reader.DSL.Ast
import Codec.TTF.Reader.Common
import Language.Haskell.TH.Syntax hiding (Prim)
import Codec.TTF.Reader.DSL.Utils

class AsIx ix where
  asIx :: (Ix a -> RawAst b) -> ix a ->  RawAst b

instance AsIx Ix where
  asIx = ($)

instance AsIx RawAst where
  asIx = flip RBind

instance AsIx (Code Id) where
  asIx = flip (RBind . mkPure)

checkpoint :: RawAst Checkpoint
checkpoint = GetCheckpoint

fromCheckpoint :: Ix Checkpoint -> RawAst a -> RawAst a
fromCheckpoint ch action = FromCheckpoint ch action

replicateIx :: (AsIx ix, KnownVec a vec) => ix Int -> RawAst a -> RawAst (vec a)
replicateIx count action = asIx (\count' -> All count' action) count

one_ :: AsIx ix => ix Int -> RawAst (LoopAction a) -> RawAst a
one_ iterations action = asIx (\iterations' -> One iterations' action) iterations

accept :: AsIx ix => ix a -> RawAst (LoopAction a)
accept = asIx \val' -> ApplyLoopAction (Accept val')

next :: RawAst (LoopAction a)
next = ApplyLoopAction Next

class Skipable ix where
  skip :: ix -> RawAst a -> RawAst a

instance AsIx ix => Skipable (ix Int) where
  skip v inner = asIx (\ix -> AdjustLen ix inner) v

instance {-# INCOHERENT #-} Skipable Int where
  skip = SkipConst

class ToInt a where
  toInt :: RawAst a -> RawAst Int

instance ToInt Int16 where
  toInt = asIx \ix -> pure_ [||int16_to_int||] ix

instance ToInt Word16 where
  toInt = asIx \ix -> pure_ [||word16_to_int||] ix

instance ToInt Word32 where
  toInt = asIx \ix -> pure_ [||word32_to_int||] ix


instance ToInt Word where
  toInt = asIx \ix -> pure_ [||word_to_int||] ix

instance ToInt Int where
  toInt = id

getWord16 :: RawAst Word
getWord16 = GetItem PIWord16

getWord32 :: RawAst Word
getWord32 = GetItem PIWord32

getInt16 :: RawAst Int
getInt16 = GetItem PIInt16

pattern (:->) :: Id Pat -> b -> (Pat, b)
pattern (:->) a b <- (MkId -> a, b) where
  (:->) (MkId a) b = (a, b)


(>>=) :: RawAst a -> (Ix a -> RawAst b) -> RawAst b
(>>=) = RBind

(>>) :: (RawAst a -> RawAst b) -> RawAst a -> RawAst b
(>>) = id

mkPure :: Code Id a -> RawAst a
mkPure expr = case expr.examineCode.runId of
  TExp e@(VarE _) -> RPure e
  TExp e@(ConE _) -> RPure e
  _ -> error "Only idents are allowed in mkPure"

data FunRep fn args res where
  Arg :: FunRep fn args res -> FunRep (arg -> fn) (arg : args) res
  Res :: FunRep res '[] res

deriving instance Show (FunRep fn args res)

class KnownFunRep fn args res | fn -> args, fn -> res where
  knownFunRep :: FunRep fn args res

instance
  (args ~ arg : args', KnownFunRep fn args' res) =>
    KnownFunRep (arg -> fn) args res
  where knownFunRep = Arg knownFunRep

instance {-# OVERLAPPABLE #-}
  (args ~ '[], fn ~ res) =>
    KnownFunRep fn args res
  where knownFunRep = Res

type family WrapIx args res where
  WrapIx '[] r = RawAst r
  WrapIx (arg : args) r = Ix arg -> WrapIx args r

pure_ :: forall fn args res. KnownFunRep fn args res => Code Id fn -> WrapIx args res
pure_ = go (knownFunRep @fn @args @res) . mkPure
  where
    go :: forall fn' args' res'. FunRep fn' args' res' -> RawAst fn' -> WrapIx args' res'
    go Res = id
    go (Arg funRep) = \f x -> go funRep (RApp f x)

case_ :: AsIx ix => ix a -> [(Pat, RawAst b)] -> RawAst b
case_ ix_ pats = asIx (\ix -> Case ix pats) ix_

ifThenElse :: AsIx ix => ix Bool -> RawAst a -> RawAst a -> RawAst a
ifThenElse cond then_ else_ = case_ cond
  [[p|True|] :-> then_,
  [p|False|] :-> else_]
