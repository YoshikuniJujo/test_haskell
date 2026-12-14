{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Weight where

import Optics

newtype Liter = Liter Double deriving Show
newtype Kilogram = Kilogram Double deriving Show

type Density = Liter -> Kilogram

water, oil, honey, mercury :: Density
water (Liter l) = Kilogram $ l * 1.0
oil (Liter l) = Kilogram $ l * 0.9
honey (Liter l) = Kilogram $ l * 1.4
mercury (Liter l) = Kilogram $ l * 13.5

newtype Gallon = Gallon Double deriving Show
newtype Pound = Pound Double deriving Show

gallonToLiter :: Gallon -> Liter
gallonToLiter (Gallon g) = Liter $ g * 4.54609

kilogramToPound :: Kilogram -> Pound
kilogramToPound (Kilogram k) = Pound $ k * 2.20462

gtWeight :: Iso Gallon Pound Liter Kilogram
gtWeight = iso gallonToLiter kilogramToPound

honeyVolume :: Pound -> Gallon
honeyVolume (Pound p) = Gallon $ p * 0.0713
