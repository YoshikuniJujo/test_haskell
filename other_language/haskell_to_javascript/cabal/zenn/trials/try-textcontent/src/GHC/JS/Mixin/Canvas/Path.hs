{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.Path where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

class P c

rect :: (JS.Value.IsJSVal c, P c) =>
	c -> Double -> Double -> Double -> Double -> IO ()
rect (JS.Value.toJSVal -> c) = js_rect c

foreign import javascript "((c, x, y, w, h) => c.rect(x, y, w, h))"
	js_rect :: JSVal -> Double -> Double -> Double -> Double -> IO ()

arc :: (JS.Value.IsJSVal c, P c) =>
	c -> Double -> Double -> Double -> Double -> Double -> Bool -> IO ()
arc (JS.Value.toJSVal -> c) = js_arc c

foreign import javascript
	"((c, x, y, r, sa, ea, ccw) => c.arc(x, y, r, sa, ea, ccw))"
	js_arc :: JSVal ->
		Double -> Double -> Double -> Double -> Double -> Bool -> IO ()

moveTo :: (JS.Value.IsJSVal c, P c) => c -> Double -> Double -> IO ()
moveTo (JS.Value.toJSVal -> c) = js_moveTo c

foreign import javascript "((c, x, y) => c.moveTo(x, y))"
	js_moveTo :: JSVal -> Double -> Double -> IO ()
