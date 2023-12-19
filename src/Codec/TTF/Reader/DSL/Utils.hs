{-# LANGUAGE DerivingVia #-}
module Codec.TTF.Reader.DSL.Utils where

import Language.Haskell.TH.Syntax 
import Control.Monad.Identity

newtype Id a = MkId { runId :: a }
  deriving (Functor, Applicative, Monad) via Identity

runID :: Id a -> a
runID x = x.runId

instance Quote Id where
  newName s = pure $ mkName s
