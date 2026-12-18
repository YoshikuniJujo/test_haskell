{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Mixin.WindowOrWorkerGlobalScope where

import GHC.JS.Prim
import GHC.JS.Foreign.Callback
import GHC.JS.Value qualified as JS.Value
import Data.Word

class W w

setInterval :: (JS.Value.IsJSVal w, W w) => w -> IO () -> Word32 -> IO Word32
setInterval w cb ms = do
	callback <- syncCallback ContinueAsync cb
	js_setInterval (JS.Value.toJSVal w) callback ms

foreign import javascript "((w, cb, ms) => w.setInterval(cb, ms))"
	js_setInterval :: JSVal -> Callback (IO ()) -> Word32 -> IO Word32
