{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RankNTypes #-}

module More where

-- import Control.Monad.Writer
import Data.Functor.Identity
import Data.Functor.Const

type Lens s t a b = forall f . Functor f => (a -> f b) -> s -> f t

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = \f s -> (`st` s) <$> f (gt s)

get :: Lens s t a b -> s -> a
get l = getConst . l Const

set :: Lens s t a b -> b -> s -> t
set l x = runIdentity . l (const $ Identity x)

lensMaybe :: (s -> a) -> (b -> s -> t) -> (a -> Maybe b) -> s -> Maybe t
lensMaybe = lens

lensIO :: (s -> a) -> (b -> s -> t) -> (a -> IO b) -> s -> IO t
lensIO = lens

getModify :: Lens s t a b -> (a -> b) -> s -> (a, t)
getModify l f = l \x -> (x, f x)

-- getModifyToGetSet :: ((a -> b) -> s -> (a, t)) -> (s -> a, b -> s -> t)
-- getModifyToGetSet gm = (fst . gm undefined, \b -> snd . gm (const b))

-- toWriter :: Monoid a => Lens s t a b -> b -> s -> (t, a)
-- toWriter l y s = runWriter $ l (\x -> do tell x; pure y) s

type Traversal s t a b = forall f . Applicative f => (a -> f b) -> s -> f t

traversal' :: (s -> Maybe a) -> (s -> a -> s) -> Traversal s s a a
traversal' gt = affineTraversal (\s -> maybe (Left s) Right (gt s))

affineTraversal :: (s -> Either t a) -> (s -> b -> t) -> Traversal s t a b
affineTraversal gt st f s = either pure ((st s <$>) . f) $ gt s

traversalWith :: Traversable tr => (s -> tr a) -> (s -> tr b -> t) -> Traversal s t a b
traversalWith gt st f s = st s <$> traverse f (gt s)
