{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Optics where

import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Tagged
import Data.Bool
import Data.Maybe
import Data.Map qualified as Map

type Optics p s t a b = p a b -> p s t

type Prism s t a b = forall p . Choice p => Optics p s t a b
type Prism' s a = Prism s s a a

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = dimap mt (either id bd) . right'

matching :: Prism s t a b -> s -> Either t a
matching = (either Right Left .) . runStar . ($ Star (Left :: a -> Either a b))

matching' = (either Right Left .) . runStar . ($ Star (Left :: a -> Either a b))

review :: Prism s t a b -> b -> t
review p = unTagged . p . Tagged

type Lens s t a b = forall p . Strong p => Optics p s t a b
type Lens' s a = Lens s s a a

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = dimap (\s -> (gt s, s)) (uncurry st) . first'

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

view' = runForget . ($ Forget id)

set :: Lens s t a b -> b -> s -> t
set = (. const) . ($)

over :: Lens s t a b -> (a -> b) -> s -> t
over = ($)

over' :: Prism s t a b -> (a -> b) -> s -> t
over' = ($)

over'' :: AffTrvsl s t a b -> (a -> b) -> s -> t
over'' = ($)

over''' :: Trvsl s t a b -> (a -> b) -> s -> t
over''' = ($)

mat :: Ord k => k -> Lens' (Map.Map k v) (Maybe v)
mat k = lens (Map.lookup k)  (maybe (Map.delete k) (Map.insert k))

just :: Prism (Maybe a) (Maybe b) a b
just = prism (maybe (Left Nothing) Right) Just

sampleMap :: Map.Map String Int
sampleMap = Map.fromList [("foo", 123), ("bar", 456), ("baz", 789)]

type AffTrvsl s t a b = forall p . (Strong p, Choice p) => p a b -> p s t
type AffTrvsl' s a = AffTrvsl s s a a

sample2 :: Map.Map String [Int]
sample2 = Map.fromList [("foo", [12, 34, 56]), ("bar", [78, 90]), ("baz", [])]

{-
trvslList :: AffTrvsl [a] [b] a b
trvslList = traverse'
-}

type Trvsl s t a b = forall p . Traversing p => Optics p s t a b
type Trvsl' s a = Trvsl s s a a

trvsl :: Traversable f => Trvsl (f a) (f b) a b
trvsl = traverse'

type Iso s t a b = forall p . Profunctor p => Optics p s t a b
type Iso' s a = Iso s s a a

iso :: (s -> a) -> (b -> t) -> Iso s t a b
iso = dimap

from :: Iso s t a b -> Iso b a t s
from i = iso (review i) (view i)

non :: Eq a => a -> Iso' (Maybe a) a
non d = iso (fromMaybe d) (\x -> bool (Just x) Nothing (x == d))

type Equality s t a b = forall p . Optics p s t a b
type Equality' s a = Equality s s a a

id' :: Equality a b a b
id' = id
