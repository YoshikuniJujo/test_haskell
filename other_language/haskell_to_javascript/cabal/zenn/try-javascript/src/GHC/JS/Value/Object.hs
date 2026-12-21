{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Object where

import GHC.JS.Value qualified as JS.Value

class JS.Value.IsV o => IsO o
