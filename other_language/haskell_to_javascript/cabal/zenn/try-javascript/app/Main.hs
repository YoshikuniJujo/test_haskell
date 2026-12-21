{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import qualified MyLib (someFunc)
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.HtmlElement.Body qualified as JS.HtmlBodyElement

main :: IO ()
main = do
  putStrLn "Hello, Haskell!"
  MyLib.someFunc
  JS.Value.consoleLog (123 :: Int)
  JS.Value.consoleLog [123 :: Int, 456, 789]
  JS.Value.consoleLog 'c'
  JS.Value.consoleLog "Hello, typed JavaScript!"
  JS.Value.consoleLog (123.0 :: Double)
  hd <- JS.Document.hasD
  if hd then realMain else putStrLn "no Document"

realMain :: IO ()
realMain = do
	mbd <- JS.HtmlBodyElement.b JS.Document.d
	maybe (putStrLn "no <body>") JS.Value.consoleLog mbd
