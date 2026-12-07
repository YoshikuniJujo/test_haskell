{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module VLPerson where

import VanLaarhovenLens

import Data.Text qualified as T

data VLPerson = VLPerson {
	vlPersonName :: String,
	vlPersonAge :: Int }
	deriving Show

data VLPerson' = VLPerson' {
	vlPersonName' :: T.Text,
	vlPersonAge' :: Int }
	deriving Show

vlPersonName'' :: VLLens VLPerson VLPerson' String T.Text
vlPersonName'' = vllens
	vlPersonName
	\nm VLPerson { vlPersonAge = ag } ->
		VLPerson' { vlPersonName' = nm, vlPersonAge' = ag }

sampleVLPerson :: VLPerson
sampleVLPerson = VLPerson {
	vlPersonName = "Saburou",
	vlPersonAge = 28 }
