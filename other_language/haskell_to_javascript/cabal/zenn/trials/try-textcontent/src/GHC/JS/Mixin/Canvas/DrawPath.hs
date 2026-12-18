{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.DrawPath where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

class D d

beginPath :: (JS.Value.IsJSVal c, D c) => c -> IO ()
beginPath (JS.Value.toJSVal -> c) = js_beginPath c

foreign import javascript "(c => c.beginPath())" js_beginPath :: JSVal -> IO ()

fill :: (JS.Value.IsJSVal c, D c) => c -> IO ()
fill (JS.Value.toJSVal -> c) = js_fill c

foreign import javascript "(c => c.fill())" js_fill :: JSVal -> IO ()
