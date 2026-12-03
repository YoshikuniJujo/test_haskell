{-# LANGUAGE RankNTypes #-}

module Data.Lens.Nano.Ops where

import Data.Monoid
import Data.Profunctor
import Data.Lens.Nano.Types

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

preview :: Prism s t a b -> s -> Maybe a
preview = (getFirst .) . runForget . ($ Forget $ First . Just)

toListOf :: Trvs s t a b -> s -> [a]
toListOf = runForget . ($ Forget (: []))
