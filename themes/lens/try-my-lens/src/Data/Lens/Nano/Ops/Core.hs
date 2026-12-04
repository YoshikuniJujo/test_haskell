{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops.Core (
	view, matching, toListOf, review, over, set
) where

import Data.Profunctor
import Data.Tagged
import Data.Lens.Nano.Types

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

matching :: Prism s t a b -> s -> Either t a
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
