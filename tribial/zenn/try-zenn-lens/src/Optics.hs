{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Optics where

import Data.Profunctor
import Data.Functor.Const

type Optics p s t a b = p a b -> p s t

type Prism s t a b = forall p . Choice p => Optics p s t a b
type Prism' s a = Prism s s a a

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = dimap mt (either id bd) . right'

-- matching :: Prism s t a b -> s -> Either t a
-- matching = runMatch . ($ Match Right)

matching :: forall s t a b . Prism s t a b -> s -> Either t a
-- matching :: forall s t a b . Prism s t a b -> s -> Either a t
-- matching :: forall s t a b . Monoid a => Prism s t a b -> s -> Const a t
-- matching :: forall s t a b . Monoid a => Prism s t a b -> s -> Const a t
-- matching :: forall r s t a b . Monoid s => Prism s t a b -> s -> Forget s s t
matching = (either Right Left .) . runStar . ($ Star (Left :: a -> Either a b))
-- matching = runStar . ($ Star Const)
-- matching p s = p . Forget $ const s
