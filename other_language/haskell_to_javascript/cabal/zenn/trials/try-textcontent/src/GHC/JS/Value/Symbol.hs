{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Symbol where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

newtype S = S { unS :: JSVal }

instance JS.Value.IsJSVal S where toJSVal (S s) = s
instance JS.Value.V S

new :: String -> IO S
new = (S <$>) . js_symbol . toJSString

foreign import javascript "(nm => Symbol(nm))" js_symbol :: JSVal -> IO JSVal

instance Eq S where
	S s1 == S s2 = s1 `js_eq` s2

foreign import javascript "((s1, s2) => s1 === s2)" js_eq :: JSVal -> JSVal -> Bool

failure, success :: S
failure = S js_failure
success = S js_success

foreign import javascript "(() => failure)" js_failure :: JSVal
foreign import javascript "(() => success)" js_success :: JSVal
