{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import qualified MyLib (someFunc)
import GHC.JS.Value qualified as JS.Value

main :: IO ()
main = do
  putStrLn "Hello, Haskell!"
  MyLib.someFunc
  JS.Value.consoleLog (123 :: Int)
  JS.Value.consoleLog [123 :: Int, 456, 789]
  JS.Value.consoleLog 'c'
  JS.Value.consoleLog "Hello, typed JavaScript!"
  JS.Value.consoleLog (123.0 :: Double)
