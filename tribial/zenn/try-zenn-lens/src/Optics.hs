{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Optics where

import Data.Profunctor

type Optics p s t a b = p a b -> p s t

type Prism s t a b = forall p . Choice p => Optics p s t a b
type Prism' s a = Prism s s a a

prism :: (s -> Either t a) -> (b -> t) -> Prism s t a b
prism mt bd = dimap mt (either id bd) . right'

-- matching :: Prism s t a b -> s -> Either t a
-- matching = runMatch . ($ Match Right)

matching :: Prism s t a b -> s -> Either t a
matching = (either Right Left .) . runStar . ($ Star Left)
