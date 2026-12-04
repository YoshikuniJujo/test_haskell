{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Build.Core where

import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Lens.Nano.Types

iso :: (s -> a) -> (b -> t) -> Iso s t a b
iso = dimap

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = \p -> dimap (\s -> (gt s, s)) (uncurry st) (first' p)

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = \p -> dimap mt (either id bd) (right' p)

trvs :: Traversable tr => (s -> tr a) -> (tr b -> s -> t) ->
	Trvs s ((tr b, tr b -> s -> t), t) a b
-- trvs gt st = \p -> dimap (\s -> (gt s, s)) (uncurry st) (first' $ traverse' p)
trvs gt st = \p -> dimap (\s -> (gt s, s)) (\(trb, s) -> ((trb, st), st trb s)) (first' $ traverse' p)
