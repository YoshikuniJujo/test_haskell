{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Document where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Node qualified as JS.Node

newtype D = D { unD :: JSVal }

instance JS.Value.IsJSVal D where toJSVal (D d) = d
instance JS.Value.V D where
	toV = JS.Node.toValue; fromV = JS.Node.fromValue

d :: D
d = D js_document

foreign import javascript "(() => document)" js_document :: JSVal
