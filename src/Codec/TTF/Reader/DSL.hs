{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilyDependencies #-}
module Codec.TTF.Reader.DSL where
import Codec.TTF.Reader.Common
import Data.Primitive.Array
import Language.Haskell.TH.Syntax
import Control.Monad.State.Strict
import Control.Monad.Identity
import qualified Data.ByteString as BS
import Data.Set (Set)
import Data.Set qualified as Set
import Control.Monad.ST
import qualified Data.ByteString.Unsafe as BS.U
import Language.Haskell.TH (pprint)


newtype Ix a = MkIx Int
  deriving newtype (Num, Show, Eq)

data Checkpoint

data RawAst a where
  Bind :: RawAst a -> (Ix a -> RawAst b) -> RawAst b
  Pure :: Exp -> RawAst a
  For :: Ix (Vec a) -> (Ix a -> RawAst b) -> RawAst (Vec b)
  App :: RawAst (a -> b) -> Ix a -> RawAst b

  ParserOperations :: ParserOperations RawAst a -> RawAst a

data ParserOperations f a where
  GetCheckpoint :: ParserOperations f Checkpoint
  FromCheckpoint :: Ix Checkpoint -> f a -> ParserOperations f a
  Some :: Ix Word16 -> f a -> ParserOperations f (Vec a)
  AdjustLen :: Ix Word16 -> f a -> ParserOperations f a
  GetItem :: PrimitiveItem a -> ParserOperations f a

-- TODO: handle unboxed arrays
type Vec a = Array a

-- type family Vec a = r | r -> a where
--   Vec Word16 = PrimArray Word16
--   Vec a = Array a

data PrimitiveItem a where
  PIWord16 :: PrimitiveItem Word16
  PIWord32 :: PrimitiveItem Word32
  PITag :: PrimitiveItem Tag

deriving instance Show (PrimitiveItem a)

checkpoint :: RawAst Checkpoint
checkpoint = ParserOperations GetCheckpoint

fromCheckpoint :: Ix Checkpoint -> RawAst a -> RawAst a
fromCheckpoint ch action = ParserOperations (FromCheckpoint ch action)

replicateIx :: Ix Word16 -> RawAst a -> RawAst (Vec a)
replicateIx count action = ParserOperations (Some count action)

skip :: Ix Word16 -> RawAst a -> RawAst a
skip len action = ParserOperations (AdjustLen len action)

getWord16 :: RawAst Word16
getWord16 = ParserOperations (GetItem PIWord16)

getWord32 :: RawAst Word32
getWord32 = ParserOperations (GetItem PIWord32)

getTag :: RawAst Tag
getTag = ParserOperations (GetItem PITag)

newtype Tag = MkTag BS.ByteString
  deriving Show

(>>=) :: RawAst a -> (Ix a -> RawAst b) -> RawAst b
(>>=) = Bind

(>>) :: (RawAst a -> RawAst b) -> RawAst a -> RawAst b
(>>) = id

mkPure :: Code Id a -> RawAst a
mkPure expr = case expr.examineCode.runId of
  TExp e@(VarE _) -> Pure e
  TExp e@(ConE _) -> Pure e
  _ -> error "Only idents are allowed in mkPure"

newtype Id a = MkId { runId :: a }
  deriving (Functor, Applicative, Monad) via Identity

instance Quote Id where
  newName _ = error "Id doesn't support `newName`"

data NormalizedApp a where
  NAHead :: Exp -> NormalizedApp a
  NAApp :: NormalizedApp (a -> b) -> (Ix a) -> NormalizedApp b

deriving instance Show (NormalizedApp a)

data NAPass = Stock | Checked

type N = Int

data NormalizedAst (p :: NAPass) a where
  Let :: (Ix a) -> NormalizedAst p a -> NormalizedAst p b -> NormalizedAst p b
  NApp :: NormalizedApp a -> NormalizedAst p a
  NFor :: (Ix (Vec a)) -> (Ix a) -> NormalizedAst p b -> NormalizedAst p (Vec b)
  NParserOperations :: ParserOperations (NormalizedAst p) a -> NormalizedAst p a

  SizeCheck :: SizeCheckDescr -> NormalizedAst Checked a -> NormalizedAst Checked a

data SizeCheckDescr
  = Constant Int
  | Ref N
  | Sum [SizeCheckDescr]
  | Mult SizeCheckDescr SizeCheckDescr
  deriving Show

instance Semigroup SizeCheckDescr where
  Sum xs <> Sum ys = sumWithConstants (xs <> ys)
  Sum xs <> y = sumWithConstants (y : xs)
  x <> Sum ys = sumWithConstants (x : ys)
  x <> y = sumWithConstants [x, y]

sumWithConstants :: [SizeCheckDescr] -> SizeCheckDescr
sumWithConstants = sum_ . go 0 where
  go x [] = [Constant x]
  go x (Constant y : ys) = go (x + y) ys
  go x (y : ys) = y : go x ys

  sum_ [x] = x
  sum_ [] = mempty
  sum_ xs = Sum xs

instance Monoid SizeCheckDescr where
  mempty = Constant 0

deriving instance Show (NormalizedAst p a)
deriving instance Show (ParserOperations (NormalizedAst p) a)

type NormalizationState = Int

normalizeApplication :: RawAst a -> NormalizedApp a
normalizeApplication (Pure a) = NAHead a
normalizeApplication (App nested i) =
  let !h = normalizeApplication nested in NAApp h i
normalizeApplication _ = error "Illegal application"

normalizeParserOperations :: ParserOperations RawAst a -> State NormalizationState (ParserOperations (NormalizedAst Stock) a)
normalizeParserOperations GetCheckpoint = pure GetCheckpoint
normalizeParserOperations (GetItem x) = pure (GetItem x)
normalizeParserOperations (FromCheckpoint x p) = FromCheckpoint x <$> normalizeASTState p
normalizeParserOperations (Some x p) = Some x <$> normalizeASTState p
normalizeParserOperations (AdjustLen x p) = AdjustLen x <$> normalizeASTState p

normalizeAST :: RawAst a -> NormalizedAst Stock a
normalizeAST ast = normalizeASTState ast `evalState` 0

normalizeASTState :: RawAst a -> State NormalizationState (NormalizedAst Stock a)
normalizeASTState (Bind var cont) = do
  i <- nextName
  nvar <- normalizeASTState var
  expr <- normalizeASTState (cont i)
  pure (Let i nvar expr)

normalizeASTState (For vec lam) = do
  n <- nextName
  lam' <- normalizeASTState (lam n)
  pure (NFor vec n lam')

normalizeASTState x@Pure{} = pure (NApp $ normalizeApplication x)
normalizeASTState x@App{} = pure (NApp $ normalizeApplication x)

normalizeASTState (ParserOperations po) = do
  po' <- normalizeParserOperations po
  pure (NParserOperations po')

nextName :: Monad m => StateT NormalizationState m (Ix a)
nextName = do
  x <- get
  modify (+1)
  pure (MkIx x)

data CheckResult = Static (SizeCheckDescr) | Dynamic (SizeCheckDescr) | None

instance Semigroup CheckResult where
  None <> x = x
  x <> None = x
  Static x <> Static y = Static (x <> y)
  Dynamic x <> Dynamic y = Dynamic (x <> y)
  Static x <> Dynamic y = Dynamic (x <> y)
  Dynamic x <> Static y = Dynamic (x <> y)

instance Monoid CheckResult where
  mempty = None

addSizeChecks :: NormalizedAst Stock a -> NormalizedAst Checked a
addSizeChecks = addSizeChecks' mempty

addSizeChecks' :: Set N -> NormalizedAst Stock a -> NormalizedAst Checked a
addSizeChecks' scope expr = addCheck checkRes expr' where
  (checkRes, expr') = checkSize scope scope expr
  addCheck None x = x
  addCheck (Dynamic descr) x = SizeCheck descr x
  addCheck (Static descr) x = SizeCheck descr x

insertIx :: Set Int -> Ix a -> Set Int
insertIx set (MkIx n) = Set.insert n set

checkSize :: Set N -> Set N -> NormalizedAst Stock a -> (CheckResult, NormalizedAst Checked a)
checkSize staticScope = go where
  go :: Set N -> NormalizedAst Stock a -> (CheckResult, NormalizedAst Checked a)
  go _ (NApp x) = (mempty, NApp x)

  go dynamicScope (Let n bind expr)
    | Dynamic{} <- bindCheckRes =
      (bindCheckRes, Let n bind' (addSizeChecks' extendedScope expr))
    | otherwise = (bindCheckRes <> exprCheckRes, Let n bind' expr')
    where
      (bindCheckRes, bind') = go dynamicScope bind
      (exprCheckRes, expr') = go extendedScope expr
      extendedScope = insertIx dynamicScope n

  go dynamicScope (NFor vec n lam) =
    NFor vec n <$> go (insertIx dynamicScope n) lam

  go dynamicScope (NParserOperations po) = goPO dynamicScope po


  goPO :: Set N -> ParserOperations (NormalizedAst Stock) a -> (CheckResult, NormalizedAst Checked a)
  goPO _ GetCheckpoint = pure (NParserOperations GetCheckpoint)

  goPO dynamicScope some'@(Some (MkIx n) p)
    | n `elem` staticScope =
      let
        (innerCheck, p') = go dynamicScope p
      in (mulCheckRes n innerCheck, NParserOperations $ Some (MkIx n) p')
    | otherwise = (Dynamic mempty, addSizeChecks' dynamicScope $ NParserOperations some')

  goPO dynamicScope (FromCheckpoint ix f) =
    let f' = addSizeChecks' dynamicScope f
      -- sic! We cannot check `FromCheckpoint` in outer computation, so we don't care, just add size checks
      -- according to current scope
    in pure (NParserOperations $ FromCheckpoint ix f')

  goPO dynamicScope adjustLen@(AdjustLen (MkIx len) f)
    | len `elem` staticScope =
      let
        lenModifier = Static (Ref len)
        (checks, f') = go dynamicScope f
      in (lenModifier <> checks, NParserOperations $ AdjustLen (MkIx len) f')
    | otherwise = (Dynamic mempty, addSizeChecks' dynamicScope $ NParserOperations adjustLen)
  goPO _ (GetItem item) = (Static (Constant (itemSize item)), NParserOperations $ GetItem item)

mulCheckRes :: N -> CheckResult -> CheckResult
mulCheckRes _ None = None
mulCheckRes n (Dynamic r) = Dynamic (Mult (Ref n) r)
mulCheckRes n (Static r) = Static (Mult (Ref n) r)

itemSize :: PrimitiveItem a -> Int
itemSize PIWord16 = 2
itemSize PIWord32 = 4
itemSize PITag = 4

type P a = State BS.ByteString a

runP :: P a -> BS.ByteString -> a
runP = evalState

pCheckSize :: Word16 -> P ()
pCheckSize size = do
  modify (expectMinLength (fromIntegral size))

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

pSome :: Word16 -> P a -> P (Vec a)
pSome len p = sFromST do
  arr <- newArray (fromIntegral len) (error "pSome")
  forIndices (fromIntegral len) \i -> do
    res <- sToST p
    writeArray arr i res
  unsafeFreezeArray arr

pAdjustLen :: Word16 -> P ()
pAdjustLen len = modify (BS.U.unsafeDrop (fromIntegral len))

pGetWord16 :: P Word16
pGetWord16 = state \bs ->
  let
    w16 = unsafeRead 0 bs
    bs' = BS.U.unsafeDrop 2 bs
  in (w16, bs')

pGetWord32 :: P Word32
pGetWord32 = state \bs ->
  let
    w32 = unsafeRead 0 bs
    bs' = BS.U.unsafeDrop 4 bs
  in (w32, bs')

pGetTag :: P Tag
pGetTag = state \bs ->
  let
    tag = MkTag $ BS.copy $ BS.U.unsafeTake 4 bs
    bs' = BS.U.unsafeDrop 4 bs
  in (tag, bs')

pFor :: Vec a -> (a -> P b) -> P (Vec b)
pFor vec lam = sFromST do
  let len = sizeofArray vec
  arr <- newArray len (error "pFor")
  forIndices len \i -> do
    res <- sToST (lam (indexArray vec i))
    writeArray arr i res
  unsafeFreezeArray arr

extractExp :: NormalizedAst Checked a -> Exp
extractExp = mkExprFromStmts . go where
  go (Let n bind expr) = (BindS (VarP (nameIx n)) (extractExp bind)) : go expr
  go (NApp app) = noBind (AppE (VarE 'pure) (buildApp app))
  go (NParserOperations po) = goPO po
  go (SizeCheck descr expr) = NoBindS (VarE 'pCheckSize `AppE` mkCheck descr) : go expr
  go (NFor vec n lam) =
    noBind (VarE 'pFor `AppE` (VarE (nameIx vec)) `AppE` (LamE [VarP (nameIx n)] (extractExp lam)))

  noBind x = [NoBindS x]

  goPO :: ParserOperations (NormalizedAst Checked) a -> [Stmt]
  goPO GetCheckpoint = noBind (VarE 'pGetCheckpoint)
  goPO (FromCheckpoint ch expr) = noBind $ VarE 'pFromCheckpoint `AppE` VarE (nameIx ch) `AppE` extractExp expr
  goPO (Some ix expr) = noBind $ VarE 'pSome `AppE` VarE (nameIx ix) `AppE` extractExp expr
  goPO (AdjustLen ix expr) = NoBindS (VarE 'pAdjustLen `AppE` VarE (nameIx ix)) : go expr
  goPO (GetItem item) = noBind $ VarE $ buildGetItem item

  nameIx (MkIx n) = name_ n

  name_ :: N -> Name
  name_ n = mkName ("x" <> show n)

  buildApp :: NormalizedApp a -> Exp
  buildApp (NAHead n) = n
  buildApp (NAApp app n) = buildApp app `AppE` VarE (nameIx n)

  mkCheck (Constant n) = LitE (IntegerL (fromIntegral n))
  mkCheck (Ref n) = VarE (name_ n)
  mkCheck (Mult a b) = mkOp '(*) (mkCheck a) (mkCheck b)
  mkCheck (Sum vars) = foldl1 (mkOp '(+)) (map mkCheck vars)

  mkOp op x y = InfixE (Just x) (VarE op) (Just y)

  buildGetItem :: PrimitiveItem a -> Name
  buildGetItem PIWord16 = 'pGetWord16
  buildGetItem PIWord32 = 'pGetWord32
  buildGetItem PITag = 'pGetTag

  mkExprFromStmts [NoBindS epxr] = epxr
  mkExprFromStmts stmts = DoE Nothing stmts


-- ** Demo


data TTFDirectory = MkTTFDirectory
  { sfntVersion   :: Word32
  , numTables     :: Word16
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
  , length   :: Word32
  }
  deriving Show

parseTTFDirectory :: RawAst TTFDirectory
parseTTFDirectory = Codec.TTF.Reader.DSL.do
  sfntVersion <- getWord32
  numTables <- getWord16
  searchRange <- getWord16
  entrySelector <- getWord16
  rangeShift <- getWord16
  tableRecords <- replicateIx numTables parseTTFTableRecord
  mkPure [||MkTTFDirectory||]
    `App` sfntVersion
    `App` numTables
    `App` searchRange
    `App` entrySelector
    `App` rangeShift
    `App` tableRecords

parseTTFTableRecord :: RawAst TTFTableRecord
parseTTFTableRecord = Codec.TTF.Reader.DSL.do
  tableTag <- getTag
  checksum <- getWord32
  offset <- getWord32
  length_ <- getWord32
  mkPure [||MkTTFTableRecord||]
    `App` tableTag
    `App` checksum
    `App` offset
    `App` length_


compileRawAst :: RawAst a -> Exp
compileRawAst = extractExp . addSizeChecks . normalizeAST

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
              pSome x1 (do {x6 <- pGetTag;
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
