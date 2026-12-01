{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import qualified MyLib (someFunc)

import GHC.JS.Value qualified as JS.Value

foreign import javascript "(() => console.log('foobar'))" foobar :: IO ()

main :: IO ()
main = do
	putStrLn "Hello, Haskell!"
	MyLib.someFunc
	foobar
	JS.Value.consoleLog (123 :: Int)
	JS.Value.consoleLog [123 :: Int, 456, 789]
	JS.Value.consoleLog 'c'
	JS.Value.consoleLog "Hello"
	JS.Value.consoleLog ["Hello", "World"]
