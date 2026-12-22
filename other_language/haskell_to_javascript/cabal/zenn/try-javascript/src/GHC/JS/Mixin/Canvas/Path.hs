{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.Path where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

class JS.Value.IsV c => P c

arc :: P c => c -> Double -> Double -> Double -> Double -> Double -> IO ()
arc (JS.Value.toJSVal -> c) = js_arc c

foreign import javascript "((c, x, y, r, b, e) => c.arc(x, y, r, b, e))"
	js_arc :: JSVal ->
		Double -> Double -> Double -> Double -> Double -> IO ()
