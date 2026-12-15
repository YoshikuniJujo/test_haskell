{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.Object (at', (^.), (.~), def)
import Control.Monad
import Data.Function
import Data.Maybe

import CheckNanoLens

-- import Lens.Micro ((.~))

import Data.Lens.Nano.Ops qualified as L
import Data.Lens.Nano.Ops.At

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
	let	foo = JS.Object.empty & at' "foo" .~ "bar"
		hoge = JS.Object.set2 "hoge" foo JS.Object.empty
		piyo = JS.Object.set2 "piyo" (123 :: Int) JS.Object.empty
	JS.Value.consoleLog foo
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.String) $ foo ^. at' "foo"
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.Other) $ JS.Object.get2 "foo" foo
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.Other) $ JS.Object.get2 "baz" foo
	JS.Value.consoleLog hoge
	JS.Value.consoleLog @JS.Value.Other
		. fromJust . ((^. at' "foo") =<<) $ hoge ^. at' "hoge"
	JS.Value.consoleLog @JS.Value.Other
--		. fromJust $ hoge ^. (at "hoge" . (. fromJust) . at "foo")
--		. fromJust $ hoge ^. (at "hoge" . (. fromMaybe JS.Object.empty) . at "foo")
		. fromJust $ hoge ^. (at' "hoge" . def JS.Object.empty . at' "foo")
	JS.Value.consoleLog piyo
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.Other) $ JS.Object.get2 "piyo" piyo
	maybe (pure ()) (JS.Value.consoleLog @Int) $ JS.Object.get2 "piyo" piyo
	print sampleView
	print sampleSet
	print sampleDelete
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.String) $ L.view (at "foo") foo
	JS.Value.consoleLog $ L.set (at "foo") (Just "hello") foo
	JS.Value.consoleLog $ L.set (at "happy") (Just "hello") foo
	JS.Value.consoleLog $ L.set (at "foo") (Nothing :: Maybe String) foo
	JS.Value.consoleLog hoge
	JS.Value.consoleLog piyo
