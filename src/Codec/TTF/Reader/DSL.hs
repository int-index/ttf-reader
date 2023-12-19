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

module Codec.TTF.Reader.DSL (
    module X,
    compileDSL,
    printRawAst
  ) where

import Language.Haskell.TH.Syntax
import qualified Data.ByteString as BS
import Language.Haskell.TH (pprint)
import Codec.TTF.Reader.DSL.Ast as X
import Codec.TTF.Reader.DSL.Runtime
import Codec.TTF.Reader.DSL.Compile
import Codec.TTF.Reader.DSL.Check
import Codec.TTF.Reader.DSL.Normalization
import Codec.TTF.Reader.DSL.Utils
import Codec.TTF.Reader.DSL.Syntax as X


compileDSL :: Quote q => RawAst a -> Code q (BS.ByteString -> a)
compileDSL = Code . pure . TExp . addRunP . extractExp . addSizeChecks . normalizeAst where
  addRunP e = VarE 'runP `AppE` e

printRawAst :: RawAst a -> String
printRawAst = pprint . unType . runID . examineCode . compileDSL
