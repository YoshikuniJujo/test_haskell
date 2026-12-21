{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Document where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget

newtype D = D { unD :: JSVal }

instance JS.Value.IsV D where toJSVal = unD
instance JS.Object.IsO D
instance JS.EventTarget.IsE D

hasD :: IO Bool
hasD = js_hasD

foreign import javascript "(() => typeof document !== 'undefined')"
	js_hasD :: IO Bool

d :: D
d = D js_d

foreign import javascript "(() => document)" js_d :: JSVal
