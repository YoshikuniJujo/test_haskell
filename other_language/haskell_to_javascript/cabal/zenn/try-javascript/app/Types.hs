{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Types where

import GHC.JS.Types

type Pos = (Double, Double)
type Ball = (DomHighResTimeStamp, Pos)
type Balls = [Ball]
