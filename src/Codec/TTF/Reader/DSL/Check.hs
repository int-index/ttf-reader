module Codec.TTF.Reader.DSL.Check where

import Language.Haskell.TH.Syntax hiding (Prim)
import Data.Set (Set)
import Data.Set qualified as Set
import Control.Monad
import Data.Functor
import Codec.TTF.Reader.DSL.Ast



data CheckResult = Static (SizeCheckDescr) | Dynamic (SizeCheckDescr) | None
  deriving Eq

instance Semigroup CheckResult where
  None <> x = x
  x <> None = x
  Static x <> Static y = Static (x <> y)
  Dynamic x <> Dynamic y = Dynamic (x <> y)
  Static x <> Dynamic y = Dynamic (x <> y)
  Dynamic x <> Static y = Dynamic (x <> y)

instance Monoid CheckResult where
  mempty = None

addSizeChecks :: Ast Normalised a -> Ast Checked a
addSizeChecks = addSizeChecks' mempty

addSizeChecks' :: Set N -> Ast Normalised a -> Ast Checked a
addSizeChecks' scope expr = addCheck checkRes expr' where
  (checkRes, expr') = checkSize scope scope expr

addCheck :: CheckResult -> Ast Checked a -> Ast Checked a
addCheck (Dynamic descr) x | descr /= mempty = SizeCheck descr x
addCheck (Static descr) x | descr /= mempty = SizeCheck descr x
addCheck _ x = x

insertIx :: Set N -> Ix a -> Set Int
insertIx set (MkIx n) = Set.insert n set

elemIx :: Ix a -> Set N -> Bool
elemIx (MkIx n) set = n `elem` set

checkSize :: Set N -> Set N -> Ast Normalised a -> (CheckResult, Ast Checked a)
checkSize staticScope = go where
  go :: Set N -> Ast Normalised a -> (CheckResult, Ast Checked a)
  go _ GetCheckpoint = pure GetCheckpoint
  go _ ThrowUnsupportedTTF = pure ThrowUnsupportedTTF
  go _ (ApplyLoopAction la) = pure (ApplyLoopAction la)
  go _ (App x) = pure (App x)
  go _ (JustIx ix) = pure (JustIx ix)
  go _ (GetItem item) = (Static (Constant (itemSize item)), GetItem item)
  go _ (Id ix) = pure (Id ix)
  go _ InputLen = pure InputLen

  go dynamicScope (Let n bind expr)
    | Dynamic{} <- bindCheckRes =
      (bindCheckRes, Let n bind' (addSizeChecks' extendedScope expr))
    | otherwise = (bindCheckRes <> exprCheckRes, Let n bind' expr')
    where
      (bindCheckRes, bind') = go dynamicScope bind
      (exprCheckRes, expr') = go extendedScope expr
      extendedScope = insertIx dynamicScope n

  go dynamicScope (For @a @v vec n lam) =
    checkSizeLoop staticScope dynamicScope n lam (SizeOf someVec (unIx vec)) (For vec n)
    where someVec = MkSVecType (knownVec @a @v)

  go dynamicScope (All n p) =
    checkSizeLoop staticScope dynamicScope n p (Ref (unIx n)) (All n)

  go dynamicScope (One n p) =
    checkSizeLoop staticScope dynamicScope n p (Ref (unIx n)) (One n)

  go dynamicScope (Case ix alts) =
    checkCase staticScope dynamicScope ix alts

  go dynamicScope (FromCheckpoint ix f) =
    pure (FromCheckpoint ix (addSizeChecks' dynamicScope f))
    -- sic! We cannot check `FromCheckpoint` in outer computation, so we don't care, just add size checks
    -- according to current scope

  go dynamicScope (SkipConst c inner) = (Static (Constant c), SkipConst c) <*> go dynamicScope inner

  go dynamicScope adjustLen@(AdjustLen (MkIx len) f)
    | len `elem` staticScope =
      let
        lenModifier = Static (Ref len)
        (checks, f') = go dynamicScope f
      in (lenModifier <> checks, AdjustLen (MkIx len) f')
    | otherwise = (Dynamic mempty, addSizeChecks' dynamicScope adjustLen)

  go dynamicScope (Debug s expr) = Debug s <$> go dynamicScope expr

checkSizeLoop :: Set N -> Set N -> Ix a -> Ast Normalised b -> SizeCheckDescr -> (Ast Checked b -> Ast Checked c) -> (CheckResult, Ast Checked c)
checkSizeLoop staticScope dynamicScope loopDriver innerComputation sizeCheckModifier buildLoop
  | loopDriver `elemIx` staticScope = case staticRes of
    Dynamic{} -> dynamicFallBack
    Static check -> (Static $ Mult sizeCheckModifier check, buildLoop checked1)
    None -> (None, buildLoop checked1)
  | otherwise = dynamicFallBack
  where
    (staticRes, checked1) = checkSize staticScope dynamicScope innerComputation
    (dynamicRes, checked2) = checkSize dynamicScope dynamicScope innerComputation

    dynamicFallBack = case dynamicRes of
      Dynamic{} -> (Dynamic mempty, buildLoop (addCheck dynamicRes checked2))
      Static check -> (Dynamic mempty, addCheck (Static $ Mult sizeCheckModifier check) $ buildLoop checked2)
      None -> (Dynamic mempty, buildLoop checked2)

checkCase :: Set N -> Set N -> Ix a -> [(Pat, Ast Normalised b)] -> (CheckResult, Ast Checked b)
checkCase _ _ scrutinee [] = pure (Case scrutinee [])
checkCase staticScope dynamicScope scrutinee (alt : alts) =
  case checkAllAlts staticScope of
    Just res -> Case scrutinee <$> res
    Nothing -> case checkAllAlts dynamicScope of
      Just (res, alts') -> (Dynamic mempty, addCheck res (Case scrutinee alts'))
      Nothing -> (Dynamic mempty, Case scrutinee ((fmap . fmap) (addSizeChecks' dynamicScope) (alt : alts)))

  where
    checkAllAlts sScope = (fmap . fmap) reverse $ foldM step (check alt <&> (:[])) alts
      where
        check (pat, expr) = (pat,) <$> checkSize sScope dynamicScope expr
        step (res, alts_) alt_ =
          let (res', alt') = check alt_ in
            if res == res' || res' == None
              then Just (res, alt' : alts_)
              else Nothing

mulCheckRes :: (Ix a) -> CheckResult -> CheckResult
mulCheckRes _ None = None
mulCheckRes (MkIx n) (Dynamic r) = Dynamic (Mult (Ref n) r)
mulCheckRes (MkIx n) (Static r) = Static (Mult (Ref n) r)

itemSize :: PrimitiveItem a -> Int
itemSize PIWord16 = 2
itemSize PIInt16 = 2
itemSize PIWord32 = 4
