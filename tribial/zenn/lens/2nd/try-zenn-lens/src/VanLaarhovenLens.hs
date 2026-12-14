{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module VanLaarhovenLens where

import Data.Functor.Identity
import Data.Functor.Const

type VLLens s t a b = forall f . Functor f => (a -> f b) -> (s -> f t)
type VLLens' s a = VLLens s s a a

vllens :: (s -> a) -> (b -> s -> t) -> VLLens s t a b
vllens gt st = \fn s -> (`st` s) <$> fn (gt s)

vlset :: VLLens s t a b -> b -> s -> t
vlset l = (runIdentity .) . l . const . Identity

vlview :: VLLens s t a b -> s -> a
vlview l = getConst . l Const

vlfst' :: VLLens' (a, b) a
vlfst' = vllens fst (\x (_, y) -> (x, y))

vlsnd' :: VLLens' (a, b) b
vlsnd' = vllens snd (\y (x, _) -> (x, y))

data VLSample = VLSample {
	vlSampleName :: (String, String),
	vlSampleAge :: Int }
	deriving Show

vlSampleName' :: VLLens' VLSample (String, String)
vlSampleName' = vllens vlSampleName (\nm s -> s { vlSampleName = nm })

vlSampleAge' :: VLLens' VLSample Int
vlSampleAge' = vllens vlSampleAge (\ag s -> s { vlSampleAge = ag })

vlSample :: VLSample
vlSample = VLSample {
	vlSampleName = ("Tarou", "Yamada"),
	vlSampleAge = 58 }

vlover :: VLLens s t a b -> (a -> b) -> s -> t
vlover l = (runIdentity .) . l . (Identity .)

type VLPrism s t a b = forall f . Applicative f => (a -> f b) -> s -> f t
type VLPrism' s a = VLPrism s s a a

vlprism :: (s -> Either t a) -> (b -> t) -> VLPrism s t a b
vlprism mt bd = \fn -> either pure ((bd <$>) . fn) . mt

vlmatching :: VLPrism s t a b -> s -> Either t a
vlmatching l = either Right Left . l Left

vlover' :: VLPrism s t a b -> (a -> b) -> s -> t
vlover' l = (runIdentity .) . l . (Identity .)
