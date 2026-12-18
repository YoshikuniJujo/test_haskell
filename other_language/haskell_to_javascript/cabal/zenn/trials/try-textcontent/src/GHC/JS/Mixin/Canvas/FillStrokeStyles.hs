{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.Canvas.FillStrokeStyles where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import Data.Word

class F c

setFillRgb :: (JS.Value.IsJSVal c, F c) => c -> Word8 -> Word8 -> Word8 -> IO ()
setFillRgb (JS.Value.toJSVal -> c) = js_setFillRgb c

foreign import javascript "((c, r, g, b) => c.fillStyle = `rgb(${r} ${g} ${b})`)"
	js_setFillRgb :: JSVal -> Word8 -> Word8 -> Word8 -> IO ()
