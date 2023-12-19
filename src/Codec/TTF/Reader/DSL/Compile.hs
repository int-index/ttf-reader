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

module Codec.TTF.Reader.DSL.Compile where

import Codec.TTF.Reader.Common
import Data.Primitive.Array
import Language.Haskell.TH.Syntax hiding (Prim)
import Data.Primitive.PrimArray
import Data.Functor
import Debug.Trace (trace)
import Control.Exception.Base
import Codec.TTF.Reader.DSL.Runtime
import Codec.TTF.Reader.DSL.Ast
import Codec.TTF.Reader.DSL.Utils

extractExp :: Ast Checked a -> Exp
extractExp = mkExprFromStmts . go where
  go (Let n (App app) expr) = (LetS [ValD (VarP (nameIx n)) (NormalB $ buildApp app) []]) : go expr
  go (Let n (Id ix) expr) = (LetS [ValD (VarP (nameIx n)) (NormalB $ VarE (nameIx ix)) []]) : go expr
  go (Let n bind expr) = (BindS (VarP (nameIx n)) (extractExp bind)) : go expr
  go (JustIx ix) = noBind (VarE (nameIx ix))
  go (App app) = noBind (AppE (VarE 'pure) (buildApp app))
  go (SizeCheck descr expr) = NoBindS (VarE 'pCheckSize `AppE` mkCheck descr) : go expr
  go (Case scrutinee alts) =
    noBind $ CaseE (VarE (nameIx scrutinee)) (map (\(pat, expr) -> Match pat (NormalB $ extractExp expr) []) alts)
  go (For @a @vec @b @vec' vec n lam) =
    noBind (VarE forName `AppE` (VarE (nameIx vec)) `AppE` (LamE [VarP (nameIx n)] (extractExp lam)))
    where
      forName = case (knownVec @a @vec, knownVec @b @vec') of
        (BoxedVec, BoxedVec) -> 'pForAA
        (PrimVec, PrimVec) -> 'pForPP
        (PrimVec, BoxedVec) -> 'pForPA
        (BoxedVec, PrimVec) -> 'pForAP
  go GetCheckpoint = noBind (VarE 'pGetCheckpoint)
  go InputLen = noBind (VarE 'pInputLen)
  go ThrowUnsupportedTTF = noBind (VarE 'throw `AppE` ConE 'UnsupportedTTF)
  go (FromCheckpoint ch expr) = noBind $ VarE 'pFromCheckpoint `AppE` varIx ch `AppE` extractExp expr
  go (SkipConst c expr) = NoBindS (VarE 'pAdjustLen `AppE` LitE (IntegerL (fromIntegral c))) : go expr
  go (AdjustLen ix expr) = NoBindS (VarE 'pAdjustLen `AppE` varIx ix) : go expr
  go (GetItem item) = noBind $ VarE $ buildGetItem item
  go (ApplyLoopAction la) = noBind (buildLoopAction la)
  go (One ix expr) = noBind $ VarE 'pOne `AppE` (varIx ix) `AppE` extractExp expr
  go (All @a @vec ix expr) = noBind $ VarE allName `AppE` varIx ix `AppE` extractExp expr
    where
      allName = case knownVec @a @vec of
        PrimVec -> 'pAllPrimArray
        BoxedVec -> 'pAllArray
  go (Debug s expr) = noBind $ runID
    [| let debug = $(pure $ extractExp expr) in debug <&> \d -> trace ($(pure str) ++ show d) d |]
      where
        str = LitE (StringL s)
  go (Id ix) = noBind (AppE (VarE 'pure) (VarE (nameIx ix)))

  noBind x = [NoBindS x]

  nameIx (MkIx n) = name_ n

  varIx ix = VarE (nameIx ix)

  name_ :: N -> Name
  name_ n = mkName ("x" <> show n)

  buildApp :: NormalizedApp a -> Exp
  buildApp (NAHead n) = n
  buildApp (NAApp app n) = buildApp app `AppE` varIx n

  -- typeRepToTHType :: T.TypeRep a -> Type
  -- typeRepToTHType (T.Con c) = ConT (mkName (show c))
  -- typeRepToTHType (T.App f arg) = typeRepToTHType f `AppT` typeRepToTHType arg

  mkCheck (Constant n) = LitE (IntegerL (fromIntegral n))
  mkCheck (Ref n) = VarE 'fromIntegral `AppE` VarE (name_ n)
  mkCheck (SizeOf (MkSVecType vec) n) = case vec of
    BoxedVec -> VarE 'sizeofArray `AppE` VarE (name_ n)
    PrimVec -> VarE 'sizeofPrimArray `AppE` VarE (name_ n)
  mkCheck (Mult a b) = mkOp '(*) (mkCheck a) (mkCheck b)
  mkCheck (Sum vars) = foldl1 (mkOp '(+)) (map mkCheck vars)

  mkOp op x y = InfixE (Just x) (VarE op) (Just y)

  buildGetItem :: PrimitiveItem a -> Name
  buildGetItem PIWord16 = 'pGetWord16
  buildGetItem PIWord32 = 'pGetWord32
  buildGetItem PIInt16 = 'pGetInt16

  mkExprFromStmts [NoBindS epxr] = epxr
  mkExprFromStmts stmts = DoE Nothing stmts

  buildLoopAction :: LoopAction a -> Exp
  buildLoopAction Next = VarE 'pure `AppE` ConE 'Nothing
  buildLoopAction (Accept ix) = VarE 'pure `AppE` (ConE 'Just `AppE` varIx ix)
