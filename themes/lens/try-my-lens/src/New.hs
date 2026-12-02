{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -fno-warn-tabs #-}

module New where

import Control.Monad
import Data.Functor.Identity
import Data.Functor.Const

type Lens s t a b = forall f . Functor f => (a -> f b) -> s -> f t

lens :: (s -> a) -> (s -> b -> t) -> Lens s t a b
-- lens gt st = \f -> (<$>) <$> st <*> f . gt
-- lens g s = ((<$>) <$> s <*>) . (. g)
-- lens gt st = \f -> lens' gt st f
lens = lens'

type Lens' m s t a b = forall f . Functor f => (a -> f b) -> m (f t)

lens' :: Applicative m => m a -> m (b -> t) -> Lens' m s t a b
lens' gt st = \f -> (<$>) <$> st <*> (f <$> gt)

-- foo :: Functor f => a -> (b -> t) -> (a -> f b) -> f t
foo :: a -> (b -> t) -> (forall f . Functor f => (a -> f b) -> f t)
foo gt st = \f -> runIdentity $ lens' (Identity gt) (Identity st) f

-- bar :: Functor f => Maybe a -> Maybe (b -> t) -> (a -> f b) -> Maybe (f t)
bar :: Maybe a -> Maybe (b -> t) ->
	(forall f . Functor f => (a -> f b) -> Maybe (f t))
bar = lens'

lensIO :: IO a -> IO (b -> t) -> (forall f . Functor f => (a -> f b) -> IO (f t))
lensIO = lens'

get :: Functor m => Lens' m s t a b -> m a
get l = getConst <$> l Const

set :: Functor m => Lens' m s t a b -> b -> m t
set l a = runIdentity <$> l (const $ Identity a)
