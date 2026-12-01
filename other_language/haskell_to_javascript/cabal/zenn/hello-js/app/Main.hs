{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import Data.Map qualified as Map
import Try.Greeting

main :: IO ()
main = do
	putStrLn "Hello, Haskell!"
	let	m = Map.singleton "foo" "bar"
	print $ m Map.!? "foo"
	putStrLn $ greeting "JavaScript"
