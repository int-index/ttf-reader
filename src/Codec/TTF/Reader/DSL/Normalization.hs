module Codec.TTF.Reader.DSL.Normalization where


import Control.Monad.State.Strict
import Codec.TTF.Reader.DSL.Ast

type NormalizationState = Int

normalizeApplication :: RawAst a -> NormalizedApp a
normalizeApplication (RPure a) = NAHead a
normalizeApplication (RApp nested i) =
  let !h = normalizeApplication nested in NAApp h i
normalizeApplication _ = error "Illegal application"

normalizeAst :: RawAst a -> Ast Normalised a
normalizeAst ast = normalizeAstM ast `evalState` 0

normalizeAstM :: RawAst a -> State NormalizationState (Ast Normalised a)
-- Interesting stuff
normalizeAstM (RBind (Id ix) cont) = normalizeAstM (cont ix)
normalizeAstM (RBind var cont) = do
  i <- nextName
  nvar <- normalizeAstM var
  expr <- normalizeAstM (cont i)
  pure (Let i nvar expr)

normalizeAstM (RFor vec lam) = do
  n <- nextName
  lam' <- normalizeAstM (lam n)
  pure (For vec n lam')

normalizeAstM (Case ix alts) = do
  alts' <- traverse (traverse normalizeAstM) alts
  pure (Case ix alts')

-- Application normalization
normalizeAstM x@RPure{} = pure (App $ normalizeApplication x)
normalizeAstM x@RApp{} = pure (App $ normalizeApplication x)

-- Just recursive calls
normalizeAstM (FromCheckpoint x p) = FromCheckpoint x <$> normalizeAstM p
normalizeAstM (One x p) = One x <$> normalizeAstM p
normalizeAstM (All x p) = All x <$> normalizeAstM p
normalizeAstM (AdjustLen x p) = AdjustLen x <$> normalizeAstM p
normalizeAstM (Let i nvar expr) = Let i <$> normalizeAstM nvar <*> normalizeAstM expr
normalizeAstM (For vec i expr) = For vec i <$> normalizeAstM expr
normalizeAstM (SkipConst val inner) = SkipConst val <$> normalizeAstM inner
normalizeAstM (Debug s expr) = Debug s <$> normalizeAstM expr

-- Trivial normalization
normalizeAstM GetCheckpoint = pure GetCheckpoint
normalizeAstM ThrowUnsupportedTTF = pure ThrowUnsupportedTTF
normalizeAstM (GetItem x) = pure (GetItem x)
normalizeAstM (ApplyLoopAction la) = pure (ApplyLoopAction la)
normalizeAstM (App app) = pure (App app)
normalizeAstM (JustIx ix) = pure (JustIx ix)
normalizeAstM (Id ix) = pure (Id ix)
normalizeAstM InputLen = pure InputLen

nextName :: Monad m => StateT NormalizationState m (Ix a)
nextName = do
  x <- get
  modify (+1)
  pure (MkIx x)
