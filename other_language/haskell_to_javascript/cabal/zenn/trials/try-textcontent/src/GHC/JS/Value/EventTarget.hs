{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.EventTarget where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import Data.Typeable (cast)

data E = forall e . JS.Value.V e => E e

instance JS.Value.IsJSVal E where toJSVal (E e) = JS.Value.toJSVal e
instance JS.Value.V E where toV = JS.Object.toValue; fromV = JS.Object.fromValue

isEventTarget :: JS.Value.IsJSVal v => v -> Bool
isEventTarget = js_isEventTarget . JS.Value.toJSVal

foreign import javascript "(v => v instanceof EventTarget)"
	js_isEventTarget :: JSVal -> Bool

class JS.Object.IsO e => IsE e

toValue :: JS.Value.V et => et -> JS.Value.Some
toValue = JS.Value.toV . E

fromValue :: JS.Value.V et => JS.Value.Some -> Maybe et
fromValue v = JS.Value.fromV v >>= \(E e) -> cast e
