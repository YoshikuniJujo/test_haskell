{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.EventTarget where

import GHC.JS.Prim
import GHC.JS.Foreign.Callback
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import Data.Typeable (cast)

import System.IO

data E = forall e . JS.Value.V e => E e

instance JS.Value.IsJSVal E where toJSVal (E e) = JS.Value.toJSVal e
instance JS.Value.V E where toV = JS.Object.toValue; fromV = JS.Object.fromValue

isEventTarget :: JS.Value.IsJSVal v => v -> Bool
isEventTarget = js_isEventTarget . JS.Value.toJSVal

foreign import javascript "(v => v instanceof EventTarget)"
	js_isEventTarget :: JSVal -> Bool

class JS.Object.IsO e => IsE e

toValue :: JS.Value.V et => et -> JS.Value.Some
toValue = JS.Value.toV . E

fromValue :: JS.Value.V et => JS.Value.Some -> Maybe et
fromValue v = JS.Value.fromV v >>= \(E e) -> cast e

onPointerDown :: IsE e => e -> (Double -> Double -> IO ()) -> IO ()
onPointerDown (JS.Value.toJSVal -> etg) lsn = do
	putStrLn "onPOijnterDown called"
--	cb <- syncCallback1 ContinueAsync \ev -> do
	cb <- syncCallback1 ThrowWouldBlock \ev -> do
		putStrLn "pointerdown!"
		hFlush stdout
		JS.Value.consoleLog "foobarbaz"
		JS.Value.consoleLog $ show (js_offsetX ev)
		lsn (js_offsetX ev) (js_offsetY ev)
	putStrLn "callback created"
	js_addPointerDownListener etg cb
	putStrLn "listner registered"
	{-
	js_addPointerDownListener etg
		=<< syncCallback1 ContinueAsync \ev -> do
			putStrLn "pointerdown!"
			lsn (js_offsetX ev) (js_offsetY ev)
			-}

foreign import javascript
	"((etg, lsn) => { console.log('register pointerdown', etg, lsn); etg.addEventListener('pointerdown', ev => { console.log('before callback'); lsn(ev); console.log('after callback') })})"
--	"((etg, lsn) => { console.log('register pointerdown', etg, lsn); etg.addEventListener('pointerdown', function(){console.log('foobar');}) })"
	js_addPointerDownListener :: JSVal -> Callback (JSVal -> IO ()) -> IO ()

foreign import javascript "(e => e.offsetX)" js_offsetX :: JSVal -> Double
foreign import javascript "(e => e.offsetY)" js_offsetY :: JSVal -> Double
