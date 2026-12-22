{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.EventTarget where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Foreign.Callback

class JS.Object.IsO e => IsE e

onPointerDown :: IsE e => e -> (Double -> Double -> IO ()) -> IO ()
onPointerDown (JS.Value.toJSVal -> etg) lsn = js_addPointerDownListener etg
	=<< syncCallback1 ThrowWouldBlock \ev ->
		lsn (js_offsetX ev) (js_offsetY ev)

foreign import javascript
	"((etg, lsn) => { etg.addEventListener('pointerdown', ev => { lsn (ev); })})"
	js_addPointerDownListener :: JSVal -> Callback (JSVal -> IO ()) -> IO ()

foreign import javascript "(e => e.offsetX)" js_offsetX :: JSVal -> Double
foreign import javascript "(e => e.offsetY)" js_offsetY :: JSVal -> Double
