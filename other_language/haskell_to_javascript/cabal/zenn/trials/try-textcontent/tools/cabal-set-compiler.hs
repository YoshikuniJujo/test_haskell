#!/usr/bin/env cabal

{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE MultilineStrings #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

{- cabal:
build-depends: base, interpolate
-}

module Main where

import System.Environment
import Data.String.Interpolate

main :: IO ()
main = do
	[cmd] <- getArgs
	let	cnt = [i|packages: .
with-compiler: #{cmd}
with-hc-pkg: #{cmd ++ "-pkg"}
|]
	writeFile "cabal.project" cnt
