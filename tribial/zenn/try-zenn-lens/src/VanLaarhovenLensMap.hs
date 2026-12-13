{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module VanLaarhovenLensMap where

import Data.Map qualified as Map
import VanLaarhovenLens

vlmat :: Ord k => k -> VLLens' (Map.Map k v) (Maybe v)
vlmat k = vllens (Map.lookup k) (maybe (Map.delete k) (Map.insert k))

vlSampleMap :: Map.Map String Int
vlSampleMap = Map.fromList [("foo", 123), ("bar", 456), ("baz", 789)]

vljust :: VLPrism' (Maybe a) a
vljust = vlprism (maybe (Left Nothing) Right) Just
