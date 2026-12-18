{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.Rect where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

class R c

fill :: (JS.Value.IsJSVal c, R c) =>
	c -> Double -> Double -> Double -> Double -> IO ()
fill (JS.Value.toJSVal -> c) = js_fill c

foreign import javascript "((c, x, y, w, h) => c.fillRect(x, y, w, h))"
	js_fill :: JSVal -> Double -> Double -> Double -> Double -> IO ()

stroke :: (JS.Value.IsJSVal c, R c) =>
	c -> Double -> Double -> Double -> Double -> IO ()
stroke (JS.Value.toJSVal -> c) = js_stroke c

foreign import javascript "((c, x, y, w, h) => c.strokeRect(x, y, w, h))"
	js_stroke :: JSVal -> Double -> Double -> Double -> Double -> IO ()
