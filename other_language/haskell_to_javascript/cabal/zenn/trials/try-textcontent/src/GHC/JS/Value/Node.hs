{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Node where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import Control.Monad
import Data.Typeable (cast)
import Data.Maybe

data N = forall n . JS.Value.V n => N n

instance JS.Value.IsJSVal N where toJSVal (N n) = JS.Value.toJSVal n
instance JS.Value.V N where
	toV = JS.EventTarget.toValue; fromV = JS.EventTarget.fromValue

class JS.EventTarget.IsE n => IsN n

toValue :: JS.Value.V n => n -> JS.Value.Some
toValue = JS.Value.toV . N

fromValue :: JS.Value.V n => JS.Value.Some -> Maybe n
fromValue v = JS.Value.fromV v >>= \(N n) -> cast n

toN :: IsN n => n -> N; toN = fromJust . JS.Value.cast

appendChild :: (IsN n, IsN m) => n -> m -> IO ()
appendChild n m = void
	$ js_appendChild (JS.Value.toJSVal $ toN n) (JS.Value.toJSVal $ toN m)

foreign import javascript "((n, m) => n.appendChild(m))"
	js_appendChild :: JSVal -> JSVal -> IO JSVal

setTextContent :: IsN n => n -> String -> IO ()
setTextContent n t =
	void $ js_setTextContent (JS.Value.toJSVal n) (toJSString t)

foreign import javascript "((n, t) => n.textContent = t)"
	js_setTextContent :: JSVal -> JSVal -> IO JSVal
