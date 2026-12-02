{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object

foreign import javascript "(() => console.log('foobar'))" foobar :: IO ()

foreign import javascript
	"((c) => { a = { b: 123, c: 456 }; d = { ...a, [c]: 789 }; console.log(d); })"
	baz :: JSVal -> IO ()

main :: IO ()
main = do
	putStrLn "Hello, Haskell!"
	foobar
	JS.Value.consoleLog (123 :: Int)
	JS.Value.consoleLog [123 :: Int, 456, 789]
	JS.Value.consoleLog 'c'
	JS.Value.consoleLog "Hello"
	JS.Value.consoleLog ["Hello", "World"]
	baz $ toJSString "c"
	baz $ toJSString "d"
	JS.Value.consoleLog JS.Object.empty
