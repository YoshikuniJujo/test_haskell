{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import Data.Maybe

foreign import javascript "(() => console.log('foobar'))" foobar :: IO ()

foreign import javascript
	"((c) => { a = { b: 123, c: 456 }; d = { ...a, [c]: 789 }; console.log(d); })"
	baz :: JSVal -> IO ()

foreign import javascript "(() => { foo(); })" js_foo :: IO ()
foreign import javascript "(() => { return isPlainObject(123); })" is123Plain :: Bool
foreign import javascript "(() => { return isPlainObject({}); })" isEmptyPlain :: Bool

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
	js_foo
	print is123Plain
	print isEmptyPlain
	let	foo = JS.Object.set JS.Object.empty "foo" "bar"
		hoge = JS.Object.set JS.Object.empty "hoge" foo
	JS.Value.consoleLog foo
	JS.Value.consoleLog $ JS.Object.get foo "foo"
	JS.Value.consoleLog $ JS.Object.get foo "baz"
	JS.Value.consoleLog hoge
	JS.Value.consoleLog
		. fromJust
		. ((`JS.Object.get` "foo") <$>)
		. JS.Value.cast
		$ JS.Object.get hoge "hoge"
