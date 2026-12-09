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

non, trvs,

-- * CONVERSION

from

) where

import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Lens.Nano.Types
import Data.Maybe

import Data.Lens.Nano.Ops.Core

(^.) :: Lens s t a b -> s -> a
(^.) = view

(#) :: Prism s t a b -> b -> t
(#) = review

preview, (^?) :: Trvs s t a b -> s -> Maybe a
preview l = either  (const Nothing) Just . matching l
(^?) = preview

(^..) :: Trvs s t a b -> s -> [a]
(^..) = toListOf

(%~) :: Trvs s t a b -> (a -> b) -> s -> t
(%~) = over

(.~) :: Trvs s t a b -> b -> s -> t
(.~) = set

non :: a -> Iso (Maybe a) b a b
non d = dimap (fromMaybe d) id

trvs :: Traversable tr => Trvs (tr a) (tr b) a b
trvs = traverse'
