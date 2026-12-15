{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops.At where

import Data.Map qualified as Map
import Data.Lens.Nano.Types
import Data.Lens.Nano.Build
import Data.Lens.Nano.Ops

class At m k v where
	getAt :: k -> m -> Maybe v
	setAt :: k -> v -> m -> m
	deleteAt :: forall v' -> (v' ~ v) =>  k -> m -> m

instance Eq k => At [(k, v)] k v where
	getAt = lookup
	setAt k v = ((k, v) :) . filter ((/= k) . fst)
	deleteAt _ k = filter ((/= k) . fst)

at :: forall m k v . At m k v => k -> Lens' m (Maybe v)
at k = lens (getAt k) (maybe (deleteAt v k) (setAt k))

sampleDict :: [(String, Int)]
sampleDict = [("foo", 123), ("bar", 456)]

sampleView :: Maybe Int
sampleView = view (at "foo") sampleDict

sampleSet :: [(String, Int)]
sampleSet = set (at "foo") (Just 321 :: Maybe Int) sampleDict

sampleDelete :: [(String, Int)]
sampleDelete = set (at "foo") (Nothing :: Maybe Int) sampleDict

data Min = Min deriving Show

instance Ord a => At [a] Min a where
	getAt _ = getAtMin
	setAt _ = setAtMin
	deleteAt _ _ = deleteAtMin

getAtMin :: Ord a => [a] -> Maybe a
getAtMin [] = Nothing
getAtMin xs = Just $ minimum xs

setAtMin :: Ord a => a -> [a] -> [a]
setAtMin mn [] = [mn]
setAtMin mn (x : xs) = mn : go x xs
	where
	go _ [] = []
	go n (y : ys)
		| y < mn = go n ys
		| n <= y = y : go n ys
		| otherwise = n : go y ys

deleteAtMin :: [a] -> [a]
deleteAtMin _ = []

instance Ord k => At (Map.Map k v) k v where
	getAt = Map.lookup; setAt = Map.insert; deleteAt _ = Map.delete
