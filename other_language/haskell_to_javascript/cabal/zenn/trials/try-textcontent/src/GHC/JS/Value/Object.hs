{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}

module GHC.JS.Value.Object where

import GHC.JS.Value qualified as JS.Value

data O = forall o . JS.Value.V o => O o
