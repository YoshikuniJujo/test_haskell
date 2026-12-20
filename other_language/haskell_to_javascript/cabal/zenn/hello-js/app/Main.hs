{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import Data.Map qualified as Map
import Try.Greeting
import GHC.JS.Prim

main :: IO ()
main = do
	putStrLn "Hello, Haskell!"
	let	m = Map.singleton "foo" "bar"
	print $ m Map.!? "foo"
	putStrLn $ greeting "JavaScript"
	js_consoleLog $ toJSString "Hello, JavaScript FFI!"
	js_sayHello
	hasd <- js_hasDocument
	print hasd

foreign import javascript "console.log" js_consoleLog :: JSVal -> IO ()

foreign import javascript "(() => console.log('Hello, nameless function!'))"
	js_sayHello :: IO ()

foreign import javascript "(() => typeof document !== 'undefined')"
	js_hasDocument :: IO Bool
