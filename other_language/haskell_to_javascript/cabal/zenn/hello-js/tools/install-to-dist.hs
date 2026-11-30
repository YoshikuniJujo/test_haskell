#!/usr/bin/env runghc

{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main where

import Data.Char
import System.Process
import System.Directory
import System.FilePath

main :: IO ()
main = do
	cwd <- getCurrentDirectory
	let	prjName = takeFileName cwd
	binPath <- chomp
		<$> readProcess "cabal" ["list-bin", prjName] ""
	let	path = binPath <.> "jsexe" </> "all.js"
	createDirectoryIfMissing False "dist"
	copyFile "index.html" "dist/index.html"
	copyFile path "dist/all.js"

chomp :: String -> String
chomp = reverse . dropWhile isSpace . reverse
