#!/usr/bin/env runghc

{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main where

import Data.Char
import System.Process
import System.Directory
import System.FilePath

main :: IO ()
main = do
	prjnm <- takeFileName <$> getCurrentDirectory
	binpth <- chomp <$> readProcess "cabal" ["list-bin", prjnm] ""
	let	apth = binpth <.> "jsexe" </> "all.js"
	createDirectoryIfMissing False "dist"
	copyFile "index.html" "dist/index.html"
	copyFile apth "dist/all.js"

chomp :: String -> String
chomp = reverse . dropWhile isSpace . reverse
