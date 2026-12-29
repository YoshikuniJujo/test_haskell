{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main where

main :: IO ()
main = interact $ unlines . process .lines

process :: [String] -> [String]
process [] = []
process (l : ls)
	| take 14 l == "\t| { method: \"" = ("* " ++ takeWhile (/= '"') (drop 14 l)) : process ls
	| otherwise = l : process ls
