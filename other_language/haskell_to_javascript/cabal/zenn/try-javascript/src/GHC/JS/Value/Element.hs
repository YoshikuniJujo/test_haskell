{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Element where

import GHC.JS.Value.Node qualified as JS.Node

class JS.Node.IsN e => IsE e
