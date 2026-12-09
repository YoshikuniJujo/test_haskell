{-# LANGUAGE BlockArguments, TupleSections #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Ops.Core (

	-- * READ

	view, matching, toListOf,

	-- * WRITE

	review, over, set,

	-- * CONVERSION

	from
) where

import Data.Profunctor
import Data.Tagged
import Data.Lens.Nano.Types

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

matching :: Trvs s t a b -> s -> Either t a
matching = (either Right Left .) . runStar . ($ Star Left)

toListOf :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))

review :: Prism s t a b -> b -> t
review l b = unTagged . l $ Tagged b

over :: Trvs s t a b -> (a -> b) -> s -> t
over = ($)

set :: Trvs s t a b -> b -> s -> t
set = (. const) . ($)

from :: Iso s t a b -> Iso b a t s
from i = dimap (review i) (view i)
