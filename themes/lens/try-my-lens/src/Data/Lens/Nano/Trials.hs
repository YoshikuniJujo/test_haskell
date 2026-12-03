{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE KindSignatures, PolyKinds #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Trials where

import Data.Functor.Identity
import Data.Profunctor
import Data.Lens.Nano.Types
import Data.Lens.Nano.Build

import GHC.Exts (TYPE)

type AnIso s t a b = Exchange a b a (Identity b) -> Exchange a b s (Identity t)

data Exchange a b s t = Exchange (s -> a) (b -> t)

instance Functor (Exchange a b s) where
	fmap f (Exchange sa bt) = Exchange sa (f . bt)

instance Profunctor (Exchange a b) where
	dimap f g (Exchange sa bt) = Exchange (sa . f) (g. bt)

from :: AnIso s t a b -> Iso b a t s
from l = withIso l $ \sa bt -> iso bt sa

withIso :: forall s t a b rep (r :: TYPE rep) .
	AnIso s t a b -> ((s -> a) -> (b -> t) -> r) -> r
withIso ai k = case ai (Exchange id Identity) of
	Exchange sa bt -> k sa (runIdentity . bt)

-- withPrism

data Market a b s t = Market (b -> t) (s -> Either t a)
