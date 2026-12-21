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
	if hasd then realMain else putStrLn "No document"

realMain :: IO ()
realMain = do
	let	bd = js_body js_document
	js_consoleLog bd
	p <- js_createParagraph js_document
	js_consoleLog p
	_ <- js_appendChild bd p
	js_setTextContent p $ toJSString "This is <p> tag."

foreign import javascript "console.log" js_consoleLog :: JSVal -> IO ()

foreign import javascript "(() => console.log('Hello, nameless function!'))"
	js_sayHello :: IO ()

foreign import javascript "(() => typeof document !== 'undefined')"
	js_hasDocument :: IO Bool

foreign import javascript "(() => document)" js_document :: JSVal
foreign import javascript "(d => d.body)" js_body :: JSVal -> JSVal

foreign import javascript "(d => d.createElement('p'))"
	js_createParagraph :: JSVal -> IO JSVal

foreign import javascript "((b, p) => b.appendChild(p))"
	js_appendChild :: JSVal -> JSVal -> IO JSVal

foreign import javascript "((p, t) => p.textContent = t)"
	js_setTextContent :: JSVal -> JSVal -> IO ()
