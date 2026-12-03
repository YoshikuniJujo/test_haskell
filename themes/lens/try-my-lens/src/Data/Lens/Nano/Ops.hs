{-# LANGUAGE RankNTypes #-}

module Data.Lens.Nano.Ops where

import Data.Monoid
import Data.Profunctor
import Data.Lens.Nano.Types

view, (^.) :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)
(^.) = view

preview, (^?) :: ATrvs s t a b -> s -> Maybe a
preview = (getFirst .) . runForget . ($ Forget $ First . Just)
(^?) = preview

toListOf, (^..) :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))
(^..) = toListOf

over, (%~) :: Trvs s t a b -> (a -> b) -> s -> t
over = ($); (%~) = over

set, (.~) :: Trvs s t a b -> b -> s -> t
set = (. const) . ($); (.~) = set
