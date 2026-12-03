{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Build where

import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Lens.Nano.Types

iso :: (s -> a) -> (b -> t) -> Iso s t a b
iso = dimap

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = \p -> dimap (\s -> (gt s, s)) (uncurry st) (first' p)

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = \p -> dimap mt (either id bd) (right' p)

trvs :: Traversable tr => Trvs (tr a) (tr b) a b
trvs = traverse'
