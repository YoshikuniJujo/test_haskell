{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Element where

import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Node qualified as JS.Node
import Data.Typeable (cast)

data E = forall e . JS.Value.V e => E e

instance JS.Value.IsJSVal E where toJSVal (E e) = JS.Value.toJSVal e
instance JS.Value.V E where
	toV = JS.Node.toValue; fromV = JS.Node.fromValue

class JS.Node.IsN e => IsE e

toValue :: JS.Value.V e => e -> JS.Value.Some
toValue = JS.Value.toV . E

fromValue :: JS.Value.V e => JS.Value.Some -> Maybe e
fromValue v = JS.Value.fromV v >>= \(E e) -> cast e
