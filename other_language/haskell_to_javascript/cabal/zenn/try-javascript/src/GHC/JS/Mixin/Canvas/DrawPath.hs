{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.DrawPath where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value

class JS.Value.IsV c => D c

begin :: D c => c -> IO ()
begin (JS.Value.toJSVal -> c) = js_begin c

foreign import javascript "(c => c.beginPath())" js_begin :: JSVal -> IO ()

fill :: D c => c -> IO ()
fill (JS.Value.toJSVal -> c) = js_fill c

foreign import javascript "(c => c.fill())" js_fill :: JSVal -> IO ()
