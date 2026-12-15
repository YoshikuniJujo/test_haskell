{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Data.Lens.Nano.Types where

import Data.Profunctor
import Data.Profunctor.Traversing

type Optic p s t a b = p a b -> p s t

type Equality s t a b = forall p . Optic p s t a b
type Iso s t a b = forall p . Profunctor p => Optic p s t a b
type Lens s t a b = forall p . Strong p => Optic p s t a b
type Prism s t a b = forall p . Choice p => Optic p s t a b
type ATrvs s t a b = forall p . (Strong p, Choice p) => Optic p s t a b
type Trvs s t a b = forall p . Traversing p => Optic p s t a b

type Equality' s a = Equality s s a a
type Iso' s a = Iso s s a a
type Lens' s a = Lens s s a a
type Prism' s a = Prism s s a a
type ATrvs' s a = ATrvs s s a a
type Trvs' s a = Trvs s s a a
