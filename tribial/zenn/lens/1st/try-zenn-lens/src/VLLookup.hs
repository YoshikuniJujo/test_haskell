{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module VLLookup where

import VanLaarhovenLens

import Data.Map qualified as M

lookup' :: Ord k => k -> VLLens (M.Map k v) (M.Map k v) (Maybe v) (Maybe v)
lookup' k = vllens (M.lookup k) (\mv m -> maybe (M.delete k m) (\v -> M.insert k v m) mv)

prism :: VLPrism (Maybe v) (Maybe v) v v
prism = vlprism (maybe (Left Nothing) Right) Just

lookup2 :: Ord k => k -> VLPrism (M.Map k v) (M.Map k v) v v
lookup2 k = lookup' k . prism
