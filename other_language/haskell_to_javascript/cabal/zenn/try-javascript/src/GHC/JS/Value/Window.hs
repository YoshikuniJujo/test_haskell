{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Window where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Types
import GHC.JS.Foreign.Callback
import Data.Int

newtype W = W { unW :: JSVal }

instance JS.Value.IsV W where toJSVal = unW
instance JS.Object.IsO W
instance JS.EventTarget.IsE W

w :: W
w = W js_w

foreign import javascript "(() => window)" js_w :: JSVal

requestAnimationFrame :: W -> (DomHighResTimeStamp -> IO ()) -> IO Int32
requestAnimationFrame (W v) lsn = js_requestAnimationFrame v
	=<< syncCallback1 ThrowWouldBlock (lsn . fromJSDouble)

foreign import javascript "((w, lsn) => w.requestAnimationFrame(lsn))"
	js_requestAnimationFrame ::
		JSVal -> Callback (JSVal -> IO ()) -> IO Int32

foreign import javascript "(x => x)" fromJSDouble :: JSVal -> Double
