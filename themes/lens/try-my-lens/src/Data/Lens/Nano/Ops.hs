{-# LANGUAGE BlockArguments, TupleSections #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops where

import Data.Monoid
import Data.Profunctor
import Data.Tagged
import Data.Lens.Nano.Types
import Data.Maybe

view, (^.) :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)
(^.) = view

review, (#) :: Prism s t a b -> b -> t
review l b = unTagged . l $ Tagged b
(#) = review

preview, (^?) :: Trvs s t a b -> s -> Maybe a
preview = (getFirst .) . runForget . ($ Forget $ First . Just)
(^?) = preview

toListOf, (^..) :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))
(^..) = toListOf

over, (%~) :: Trvs s t a b -> (a -> b) -> s -> t
over = ($); (%~) = over

set, (.~) :: Trvs s t a b -> b -> s -> t
set = (. const) . ($); (.~) = set

non :: a -> Iso (Maybe a) b a b
non d = dimap (fromMaybe d) id

matching :: ATrvs s t a b -> s -> Either t a
matching = runMatch . ($ Match Right)

newtype Match a s t = Match { runMatch :: s -> Either t a }

instance Profunctor (Match a) where
	dimap f g (Match seta) = Match $ either (Left . g) Right . seta . f

instance Choice (Match a) where
	left' (Match seta) = Match
		$ either (either (Left . Left) Right . seta) (Left . Right)

instance Strong (Match a) where
	first' (Match seta) = Match $ \(s, c) ->
		either (Left . (, c)) Right (seta s)
