{-# LANGUAGE BlockArguments, TupleSections #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops.Core (

	-- * READ

	view, preview, matching, toListOf,

	-- * WRITE

	review, over, set,

	-- * CONVERSION

	from
) where

import Data.Monoid
import Data.Profunctor
import Data.Tagged
import Data.Lens.Nano.Types

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

preview :: Trvs s t a b -> s -> Maybe a
preview = (getFirst .) . runForget . ($ Forget $ First . Just)

matching :: ATrvs s t a b -> s -> Either t a
matching = runMatch . ($ Match Right)

toListOf :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))

review :: Prism s t a b -> b -> t
review l b = unTagged . l $ Tagged b

over :: Trvs s t a b -> (a -> b) -> s -> t
over = ($)

set :: Trvs s t a b -> b -> s -> t
set = (. const) . ($)

newtype Match a s t = Match { runMatch :: s -> Either t a }

instance Profunctor (Match a) where
	dimap f g (Match seta) = Match $ either (Left . g) Right . seta . f

instance Choice (Match a) where
	left' (Match seta) = Match
		$ either (either (Left . Left) Right . seta) (Left . Right)

instance Strong (Match a) where
	first' (Match seta) =
		Match $ \(s, c) -> either (Left . (, c)) Right (seta s)

from :: Iso s t a b -> Iso b a t s
from i = dimap (review i) (view i)
