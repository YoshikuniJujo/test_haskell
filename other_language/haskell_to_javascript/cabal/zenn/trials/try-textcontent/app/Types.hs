module Types where

import GHC.JS.Types

type Ball = (DOMHighResTimeStamp, (Double, Double))
type Balls = [Ball]
