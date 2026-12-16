{-# LANGUAGE BlockArguments, TupleSections #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops (

-- * READ

(^.), view, (^?), preview, (^..), toListOf,

-- * WRITE

(#), review, (%~), over, (.~), set,

-- * OPTICS

id', def, just, trvs, Nonable(..), non,

-- * CONVERSION

from

) where

import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Lens.Nano.Types
import Data.Bool
import Data.Maybe

import Data.Lens.Nano.Build
import Data.Lens.Nano.Ops.Core

infixl 8 ^.

(^.) :: s -> Lens s t a b -> a
s ^. l = view l s

(#) :: Prism s t a b -> b -> t
(#) = review

preview, (^?) :: Trvs s t a b -> s -> Maybe a
preview l = either  (const Nothing) Just . matching l
(^?) = preview

(^..) :: Trvs s t a b -> s -> [a]
(^..) = toListOf

(%~) :: Trvs s t a b -> (a -> b) -> s -> t
(%~) = over

infixr 4 .~

(.~) :: Trvs s t a b -> b -> s -> t
(.~) = set

id' :: Equality a b a b
id' = id

def :: Eq a => a -> Iso' (Maybe a) a
def d = dimap (fromMaybe d) (\x -> bool (Just x) Nothing (x == d))

class Nonable n where nothing :: n; isNon :: n -> Bool

instance Nonable [a] where nothing = []; isNon = null

non :: Nonable a => Iso' (Maybe a) a
non = dimap (fromMaybe nothing) (\x -> bool (Just x) Nothing (isNon x))

trvs :: Traversable tr => Trvs (tr a) (tr b) a b
trvs = traverse'

just :: Prism (Maybe a) (Maybe b) a b
just = prism (maybe (Left Nothing) Right) Just
