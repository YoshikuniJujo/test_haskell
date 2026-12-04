module Examples where

data Tree a = Tip | Node a (Tree a) (Tree a) deriving Show

instance Functor Tree where
	_ `fmap` Tip = Tip
	f `fmap` Node x l r = Node (f x) (f `fmap` l) (f `fmap` r)

instance Foldable Tree where
	_ `foldMap` Tip = mempty
	f `foldMap` Node x l r = f `foldMap` l <> f x <> f `foldMap` r

instance Traversable Tree where
	f `traverse` Tip = pure Tip
	f `traverse` Node x l r = Node <$> f x <*> f `traverse` l <*> f `traverse` r

sampleTree :: Tree Int
sampleTree = Node 123
	(Node 456 Tip (Node 789 Tip Tip))
	(Node 987 (Node 654 Tip Tip) Tip)
