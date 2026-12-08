{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module VanLaarhovenLensMap where

import Data.Map qualified as Map
import VanLaarhovenLens

mat :: Ord k => k -> VLLens' (Map.Map k v) (Maybe v)
mat k = vllens (Map.lookup k) (maybe (Map.delete k) (Map.insert k))

sampleMap :: Map.Map String Int
sampleMap = Map.fromList [("foo", 123), ("bar", 456), ("baz", 789)]

just :: VLPrism' (Maybe a) a
just = vlprism (maybe (Left Nothing) Right) Just
