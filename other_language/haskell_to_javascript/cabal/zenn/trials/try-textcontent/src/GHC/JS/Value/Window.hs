{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Window where

import GHC.JS.Prim
import GHC.JS.Foreign.Callback
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Mixin.WindowOrWorkerGlobalScope qualified as WindowOrWorkerGlobalScope

-- import Data.Word
import Data.Int

newtype W = W { unW :: JSVal }

instance JS.Value.IsJSVal W where toJSVal (W v) = v
instance JS.Value.V W where
	toV = JS.EventTarget.toValue; fromV = JS.EventTarget.fromValue

instance WindowOrWorkerGlobalScope.W W

w :: W
w = W js_window

foreign import javascript "(() => window)" js_window :: JSVal

type DOMHighResTimeStamp = Double

requestAnimationFrame :: W -> (DOMHighResTimeStamp -> IO ()) -> IO Int32
requestAnimationFrame (W v) lsn =
	js_requestAnimationFrame v =<< syncCallback1 ContinueAsync (lsn . fromJSDouble)

foreign import javascript "((w, lsn) => w.requestAnimationFrame(lsn))"
	js_requestAnimationFrame :: JSVal -> Callback (JSVal -> IO ()) -> IO Int32

foreign import javascript "(x => x)" toJSDouble :: Double -> JSVal
foreign import javascript "(x => x)" fromJSDouble :: JSVal -> Double
