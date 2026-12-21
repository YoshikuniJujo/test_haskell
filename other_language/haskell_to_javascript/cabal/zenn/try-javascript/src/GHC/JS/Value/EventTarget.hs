{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.EventTarget where

import GHC.JS.Value.Object qualified as JS.Object

class JS.Object.IsO e => IsE e
