{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value where

import GHC.JS.Prim
import Data.Foldable
import System.IO.Unsafe

class IsV v where
	toJSVal :: v -> JSVal
	toJSValList :: [v] -> JSVal
	toJSValList = freezePerformIO . arrayFromList

instance IsV v => IsV [v] where toJSVal = toJSValList

arrayFromList :: IsV v => [v] -> IO JSVal
arrayFromList vs = do
	a <- js_newArray
	for_ vs $ js_arrayPush a . toJSVal
	return a

foreign import javascript "(() => [])" js_newArray :: IO JSVal

foreign import javascript "((a, v) => a.push(v))"
	js_arrayPush :: JSVal -> JSVal -> IO ()

freezePerformIO :: IO JSVal -> JSVal
freezePerformIO = unsafePerformIO . (js_freeze =<<)

foreign import javascript "(o => Object.freeze(o))"
	js_freeze :: JSVal -> IO JSVal

consoleLog :: IsV v => v -> IO ()
consoleLog = js_consoleLog . toJSVal

foreign import javascript "console.log" js_consoleLog :: JSVal -> IO ()

instance IsV Int where toJSVal = toJSInt
instance IsV Char where toJSVal = toJSString . (: []); toJSValList = toJSString

instance IsV Double where toJSVal = toJSDouble

foreign import javascript "(n => n)" toJSDouble :: Double -> JSVal
