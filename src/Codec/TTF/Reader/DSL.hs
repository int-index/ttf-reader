{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}
{-# LANGUAGE LambdaCase #-}

module Codec.TTF.Reader.DSL where
import Codec.TTF.Reader.Common
import Data.Primitive.Array
import Language.Haskell.TH.Syntax hiding (Prim)
import Control.Monad.State.Strict
import Control.Monad.Identity
import qualified Data.ByteString as BS
import Data.Set (Set)
import Data.Set qualified as Set
import Control.Monad.ST
import qualified Data.ByteString.Unsafe as BS.U
import Language.Haskell.TH (pprint)
import Data.Primitive.PrimArray
import Data.Primitive.Types (Prim)
import GHC.Records
import GHC.TypeLits
import Type.Reflection qualified as T
import Data.Proxy
import Control.Monad
import Data.Functor
import Control.Exception (throw)
import Debug.Trace (trace)


newtype Ix a = MkIx Int
  deriving newtype (Num, Show, Eq)

unIx :: Ix a -> N
unIx (MkIx n) = n

instance (KnownSymbol fld, HasField fld a b) => HasField fld (Ix a) (RawAst b) where
  getField ix = RPure (VarE 'getField `AppTypeE` LitT (StrTyLit fldStr)) `RApp` ix
    where fldStr = symbolVal (Proxy @fld)

type Checkpoint = BS.ByteString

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
  One :: Ix Word16 -> Ast p (LoopAction a) -> Ast p a
  All :: KnownVec a vec => Ix Int -> Ast p a -> Ast p (vec a)
  AdjustLen :: Ix Word32 -> Ast p a -> Ast p a
  SkipConst :: Int -> Ast p a -> Ast p a
  GetItem :: PrimitiveItem a -> Ast p a
  GetTaggedBytes :: (T.Typeable a, StaticSize a) => Ast p (TaggedBytes a)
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
  PIWord16 :: PrimitiveItem Word16
  PIInt16 :: PrimitiveItem Int16

  PIWord32 :: PrimitiveItem Word32
  PITag :: PrimitiveItem Tag

deriving instance Show (PrimitiveItem a)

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

one_ :: AsIx ix => ix Word16 -> RawAst (LoopAction a) -> RawAst a
one_ iterations action = asIx (\iterations' -> One iterations' action) iterations

accept :: AsIx ix => ix a -> RawAst (LoopAction a)
accept = asIx \val' -> ApplyLoopAction (Accept val')

next :: RawAst (LoopAction a)
next = ApplyLoopAction Next

class Skipable ix where
  skip :: ix -> RawAst a -> RawAst a

instance AsIx ix => Skipable (ix Word32) where
  skip v inner = asIx (\ix -> AdjustLen ix inner) v

instance {-# INCOHERENT #-} Skipable Int where
  skip = SkipConst

class ToInt a where
  toInt :: RawAst a -> RawAst Int

instance ToInt Int16 where
  toInt = asIx \ix -> pure_ [||int16_to_int||] ix

instance ToInt Word16 where
  toInt = asIx \ix -> pure_ [||word16_to_int||] ix

instance ToInt Int where
  toInt = id

getWord16 :: RawAst Word16
getWord16 = GetItem PIWord16

getWord32 :: RawAst Word32
getWord32 = GetItem PIWord32

getInt16 :: RawAst Int16
getInt16 = GetItem PIInt16

getTag :: RawAst Tag
getTag = GetItem PITag

getTaggedBytes :: (T.Typeable a, StaticSize a) => RawAst (TaggedBytes a)
getTaggedBytes = GetTaggedBytes

pattern (:->) :: Id Pat -> b -> (Pat, b)
pattern (:->) a b <- (MkId -> a, b) where
  (:->) (MkId a) b = (a, b)

newtype Tag = MkTag BS.ByteString
  deriving Show

instance StaticSize Tag where
  sizeOf = 4

instance UnsafeRead Tag where
  unsafeRead offset =
    MkTag . BS.copy . BS.U.unsafeTake 4 . BS.U.unsafeDrop offset
  unsafeReadAtIndex offset index =
    MkTag . BS.copy . BS.U.unsafeTake 4 . BS.U.unsafeDrop (index * 4) . BS.U.unsafeDrop offset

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

newtype Id a = MkId { runId :: a }
  deriving (Functor, Applicative, Monad) via Identity

runID :: Id a -> a
runID x = x.runId

instance Quote Id where
  newName s = pure $ mkName s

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

type NormalizationState = Int

normalizeApplication :: RawAst a -> NormalizedApp a
normalizeApplication (RPure a) = NAHead a
normalizeApplication (RApp nested i) =
  let !h = normalizeApplication nested in NAApp h i
normalizeApplication _ = error "Illegal application"


normalizeAst :: RawAst a -> Ast Normalised a
normalizeAst ast = normalizeAstM ast `evalState` 0

normalizeAstM :: RawAst a -> State NormalizationState (Ast Normalised a)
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

normalizeAstM (JustIx ix) = pure (JustIx ix)
normalizeAstM x@RPure{} = pure (App $ normalizeApplication x)
normalizeAstM x@RApp{} = pure (App $ normalizeApplication x)

normalizeAstM GetCheckpoint = pure GetCheckpoint
normalizeAstM ThrowUnsupportedTTF = pure ThrowUnsupportedTTF
normalizeAstM GetTaggedBytes = pure GetTaggedBytes
normalizeAstM (GetItem x) = pure (GetItem x)
normalizeAstM (FromCheckpoint x p) = FromCheckpoint x <$> normalizeAstM p
normalizeAstM (ApplyLoopAction la) = pure (ApplyLoopAction la)
normalizeAstM (One x p) = One x <$> normalizeAstM p
normalizeAstM (All x p) = All x <$> normalizeAstM p
normalizeAstM (AdjustLen x p) = AdjustLen x <$> normalizeAstM p
normalizeAstM (Let i nvar expr) = Let i <$> normalizeAstM nvar <*> normalizeAstM expr
normalizeAstM (For vec i expr) = For vec i <$> normalizeAstM expr
normalizeAstM (App app) = pure (App app)
normalizeAstM (SkipConst val inner) = SkipConst val <$> normalizeAstM inner
normalizeAstM (Debug s expr) = Debug s <$> normalizeAstM expr
normalizeAstM (Id ix) = pure (Id ix)


nextName :: Monad m => StateT NormalizationState m (Ix a)
nextName = do
  x <- get
  modify (+1)
  pure (MkIx x)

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
  go _ (GetTaggedBytes @tag) = (Static $ Constant (sizeOf @tag), GetTaggedBytes)
  go _ (GetItem item) = (Static (Constant (itemSize item)), GetItem item)
  go _ (Id ix) = pure (Id ix)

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
itemSize PITag = 4

type P a = State BS.ByteString a

runP :: P a -> BS.ByteString -> a
runP = evalState

pCheckSize :: Int -> P ()
pCheckSize size = do
  modify (expectMinLength size)

pGetCheckpoint :: P BS.ByteString
pGetCheckpoint = get

pFromCheckpoint :: BS.ByteString -> P a -> P a
pFromCheckpoint bs action = do
  curr <- get
  put bs *> action <* put curr

sFromST :: (forall s. StateT BS.ByteString (ST s) a) -> P a
sFromST p = state \bs -> runST $ runStateT p bs

sToST :: P a -> StateT BS.ByteString (ST s) a
sToST p_ = StateT \bs -> pure $ runState p_ bs

pOne :: Word16 -> P (Maybe a) -> P a
pOne iterations p = go 0 where
  go n | n < iterations = do
    p Prelude.>>= \case
      Just a -> pure a
      Nothing -> go (n + 1)
  go _ = error "pOne"

pAllArray :: Int -> P a -> P (Array a)
pAllArray len p = sFromST do
  arr <- newArray len (error "pAll")
  forIndices len \i -> do
    res <- sToST p
    writeArray arr i res
  unsafeFreezeArray arr

pAllPrimArray :: Prim a => Int -> P a -> P (PrimArray a)
pAllPrimArray len p = sFromST do
  arr <- newPrimArray len
  forIndices len \i -> do
    res <- sToST p
    writePrimArray arr i res
  unsafeFreezePrimArray arr

pAdjustLen :: Word32 -> P ()
pAdjustLen len = modify (BS.U.unsafeDrop (fromIntegral len))

pGetTaggedBytes :: forall a. (StaticSize a) => P (TaggedBytes a)
pGetTaggedBytes = state \bs ->
  let bs' = BS.U.unsafeDrop (sizeOf @a) bs
  in (TagBytes bs, bs')
{-# INLINE pGetTaggedBytes #-}

getStaticSized :: forall a. (StaticSize a, UnsafeRead a) => P a
getStaticSized = unsafeRead 0 . untagBytes <$> pGetTaggedBytes @a
{-# INLINE getStaticSized #-}

pGetWord16 :: P Word16
pGetWord16 = getStaticSized

pGetWord32 :: P Word32
pGetWord32 = getStaticSized

pGetInt16 :: P Int16
pGetInt16 = getStaticSized

pGetTag :: P Tag
pGetTag = getStaticSized

pForAA :: Array a -> (a -> P b) -> P (Array b)
pForAA vec lam = sFromST do
  let len = sizeofArray vec
  arr <- newArray len (error "pFor")
  forIndices len \i -> do
    res <- sToST (lam (indexArray vec i))
    writeArray arr i res
  unsafeFreezeArray arr

pForPP :: (Prim a, Prim b) => PrimArray a -> (a -> P b) -> P (PrimArray b)
pForPP vec lam = sFromST do
  let len = sizeofPrimArray vec
  arr <- newPrimArray len
  forIndices len \i -> do
    res <- sToST (lam (indexPrimArray vec i))
    writePrimArray arr i res
  unsafeFreezePrimArray arr

pForAP :: Prim b => Array a -> (a -> P b) -> P (PrimArray b)
pForAP vec lam = sFromST do
  let len = sizeofArray vec
  arr <- newPrimArray len
  forIndices len \i -> do
    res <- sToST (lam (indexArray vec i))
    writePrimArray arr i res
  unsafeFreezePrimArray arr

pForPA :: Prim a => PrimArray a -> (a -> P b) -> P (Array b)
pForPA vec lam = sFromST do
  let len = sizeofPrimArray vec
  arr <- newArray len (error "pFor")
  forIndices len \i -> do
    res <- sToST (lam (indexPrimArray vec i))
    writeArray arr i res
  unsafeFreezeArray arr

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
  go ThrowUnsupportedTTF = noBind (VarE 'throw `AppE` ConE 'UnsupportedTTF)
  go (GetTaggedBytes @tag) = noBind (VarE 'pGetTaggedBytes `AppTypeE` typeRepToTHType (T.typeRep @tag))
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

  typeRepToTHType :: T.TypeRep a -> Type
  typeRepToTHType (T.Con c) = ConT (mkName (show c))
  typeRepToTHType (T.App f arg) = typeRepToTHType f `AppT` typeRepToTHType arg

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
  buildGetItem PITag = 'pGetTag

  mkExprFromStmts [NoBindS epxr] = epxr
  mkExprFromStmts stmts = DoE Nothing stmts

  buildLoopAction :: LoopAction a -> Exp
  buildLoopAction Next = VarE 'pure `AppE` ConE 'Nothing
  buildLoopAction (Accept ix) = VarE 'pure `AppE` (ConE 'Just `AppE` varIx ix)

-- ** Demo

data TTFDirectory = MkTTFDirectory
  { sfntVersion   :: Word32
  , numTables     :: Int
  , searchRange   :: Word16
  , entrySelector :: Word16
  , rangeShift    :: Word16
  , tableRecords  :: Array TTFTableRecord
  }
  deriving Show

data TTFTableRecord = MkTTFTableRecord
  { tableTag :: Tag
  , checksum :: Word32
  , offset   :: Word32
  , length_  :: Word32
  }
  deriving Show

parseTTFDirectory :: RawAst TTFDirectory
parseTTFDirectory = Codec.TTF.Reader.DSL.do
  sfntVersion <- getWord32
  numTables <- toInt getWord16
  searchRange <- getWord16
  entrySelector <- getWord16
  rangeShift <- getWord16
  tableRecords <- replicateIx numTables parseTTFTableRecord
  pure_ [||MkTTFDirectory||] sfntVersion numTables searchRange entrySelector rangeShift tableRecords

parseTTFTableRecord :: RawAst TTFTableRecord
parseTTFTableRecord = Codec.TTF.Reader.DSL.do
  tableTag <- getTag
  checksum <- getWord32
  offset <- getWord32
  length_ <- getWord32
  pure_ [||MkTTFTableRecord||] tableTag checksum offset length_

compileRawAst :: RawAst a -> Exp
compileRawAst = extractExp . addSizeChecks . normalizeAst

printRawAst :: RawAst a -> String
printRawAst = pprint . compileRawAst

{-
do {pCheckSize 12;
    x0 <- pGetWord32;
    x1 <- pGetWord16;
    x2 <- pGetWord16;
    x3 <- pGetWord16;
    x4 <- pGetWord16;
    x5 <- do {pCheckSize (x1 * 16);
              pAll x1 (do {x6 <- pGetTag;
                            x7 <- pGetWord32;
                            x8 <- pGetWord32;
                            x9 <- pGetWord32;
                            pure (MkTTFTableRecord x6 x7 x8 x9)})};
    pure (MkTTFDirectory x0 x1 x2 x3 x4 x5)}
-}

{-
MkTTFDirectory
  {sfntVersion = 65536,
   numTables = 21,
   searchRange = 256,
   entrySelector = 4,
   rangeShift = 80,
   tableRecords =
     [MkTTFTableRecord
        {tableTag = MkTag "DSIG",
         checksum = 3233081107,
         offset = 344024,
         length = 6420},
      MkTTFTableRecord
        {tableTag = MkTag "GPOS",
         checksum = 41057564,
         offset = 235800,
         length = 94190},
      MkTTFTableRecord
        {tableTag = MkTag "GSUB",
         checksum = 1435357628,
         offset = 329992,
         length = 14032},
      MkTTFTableRecord
        {tableTag = MkTag "LTSH",
         checksum = 2037051298,
         offset = 5620,
         length = 1267},
      MkTTFTableRecord
        {tableTag = MkTag "OS/2",
         checksum = 2301557045,
         offset = 472,
         length = 96},
      MkTTFTableRecord
        {tableTag = MkTag "VDMX",
         checksum = 1943698312,
         offset = 6888,
         length = 1504},
      MkTTFTableRecord
        {tableTag = MkTag "cmap",
         checksum = 3467608542,
         offset = 36296,
         length = 1482},
      MkTTFTableRecord
        {tableTag = MkTag "cvt ",
         checksum = 317786475,
         offset = 39724,
         length = 266},
      MkTTFTableRecord
        {tableTag = MkTag "fpgm",
         checksum = 1992115396,
         offset = 37780,
         length = 1571},
      MkTTFTableRecord
        {tableTag = MkTag "gasp",
         checksum = 1638409,
         offset = 235784,
         length = 16},
      MkTTFTableRecord
        {tableTag = MkTag "glyf",
         checksum = 4276938222,
         offset = 42520,
         length = 130320},
      MkTTFTableRecord
        {tableTag = MkTag "hdmx",
         checksum = 2722614626,
         offset = 8392,
         length = 27904},
      MkTTFTableRecord
        {tableTag = MkTag "head",
         checksum = 4284458710,
         offset = 348,
         length = 54},
      MkTTFTableRecord
        {tableTag = MkTag "hhea",
         checksum = 142805262,
         offset = 404,
         length = 36},
      MkTTFTableRecord
        {tableTag = MkTag "hmtx",
         checksum = 1417852595,
         offset = 568,
         length = 5052},
      MkTTFTableRecord
        {tableTag = MkTag "kern",
         checksum = 624306810,
         offset = 172840,
         length = 50424},
      MkTTFTableRecord
        {tableTag = MkTag "loca",
         checksum = 2811504234,
         offset = 39992,
         length = 2528},
      MkTTFTableRecord
        {tableTag = MkTag "maxp",
         checksum = 179898463,
         offset = 440,
         length = 32},
      MkTTFTableRecord
        {tableTag = MkTag "name",
         checksum = 1757438093,
         offset = 223264,
         length = 1080},
      MkTTFTableRecord
        {tableTag = MkTag "post",
         checksum = 1039037400,
         offset = 224344,
         length = 11437},
      MkTTFTableRecord
        {tableTag = MkTag "prep",
         checksum = 3891498126,
         offset = 39352,
         length = 371}]}
-}
