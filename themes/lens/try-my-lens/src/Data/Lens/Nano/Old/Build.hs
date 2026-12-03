{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Old.Build where

import Data.Lens.Nano.Old.Types

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = \f s -> (`st` s) <$> f (gt s)

affineTraversal :: (s -> Either t a) -> (s -> b -> t) -> Traversal s t a b
affineTraversal gt st = \f s -> either pure ((st s <$>) . f) $ gt s

affineTraversal' :: (s -> Maybe a) -> (s -> a -> s) -> Traversal' s a
affineTraversal' gt = affineTraversal \s -> maybe (Left s) Right (gt s)

traversalWith ::
	Traversable tr => (s -> tr a) -> (s -> tr b -> t) -> Traversal s t a b
traversalWith gt st f s = st s <$> traverse f (gt s)

traversal :: (s -> [a]) -> (s -> [b] -> t) -> Traversal s t a b
traversal = traversalWith

traversal' :: (s -> [a]) -> (s -> [a] -> Maybe s) -> Traversal' s a
traversal' gt st f s = maybe s id <$> traversal gt st f s

traversedWith :: Traversable tr => Traversal s t a b -> Traversal (tr s) (tr t) a b
traversedWith g = traverse . g

traversed :: Traversable tr => Traversal (tr a) (tr b) a b
traversed = traverse
