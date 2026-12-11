{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Optics where

import Data.Profunctor
import Data.Tagged

type Optics p s t a b = p a b -> p s t

type Prism s t a b = forall p . Choice p => Optics p s t a b
type Prism' s a = Prism s s a a

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = dimap mt (either id bd) . right'

matching :: Prism s t a b -> s -> Either t a
matching = (either Right Left .) . runStar . ($ Star (Left :: a -> Either a b))

review :: Prism s t a b -> b -> t
review p = unTagged . p . Tagged

type Lens s t a b = forall p . Strong p => Optics p s t a b
type Lens' s a = Lens s s a a

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = dimap (\s -> (gt s, s)) (uncurry st) . first'

view :: Lens s t a b -> s -> a
view = runForget . ($ Forget id)

set :: Lens s t a b -> b -> s -> t
set = (. const) . ($)

over :: Lens s t a b -> (a -> b) -> s -> t
over = ($)
