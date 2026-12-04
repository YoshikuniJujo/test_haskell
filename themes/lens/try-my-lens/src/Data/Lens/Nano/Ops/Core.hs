{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops.Core where

import Data.Monoid
import Data.Profunctor
import Data.Profunctor.Traversing
import Data.Tagged
import Data.Lens.Nano.Types
import Data.Maybe

view, (^.) :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)
(^.) = view

review :: Prism s t a b -> b -> t
review l b = unTagged . l $ Tagged b

over, (%~) :: Trvs s t a b -> (a -> b) -> s -> t
over = ($); (%~) = over

set, (.~) :: Trvs s t a b -> b -> s -> t
set = (. const) . ($); (.~) = set

matching :: Prism s t a b -> s -> Either t a
matching = runMatch . ($ Match Right)

toListOf, (^..) :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))
(^..) = toListOf

def :: a -> Iso (Maybe a) b a b
def d = dimap (fromMaybe d) id

newtype Match a s t = Match { runMatch :: s -> Either t a }

instance Profunctor (Match a) where
	dimap f g (Match seta) = Match $ either (Left . g) Right . seta . f

instance Choice (Match a) where
	left' (Match seta) = Match
		$ either (either (Left . Left) Right . seta) (Left . Right)

newtype Structure f tr r a b = Structure { runStructure :: a -> r }

instance Profunctor (Structure f tr r) where
--	dimap f _ (Structure k) = Structure $ k . f

instance Strong (Structure f tr r) where
--	first' (Structure k) = Structure $ k . fst

instance Choice (Structure f tr r) where
--	left' (Structure k) = Structure (either k (const ))

instance Traversing (Structure f tr r) where
--	traverse' (Structure h) = Structure (traverse' h)

viewTrvs :: Trvs s ((tr a, x), s) a a -> s -> tr a
viewTrvs l s = fst . fst $ over l id s

setTrvs :: Trvs s ((x, tr b -> s -> t), t) b b -> s -> tr b -> s -> t
setTrvs l s = snd . fst $ over l id s
