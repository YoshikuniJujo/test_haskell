{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Weight where

import Optics

newtype Liter = Liter Double deriving Show
newtype Kilogram = Kilogram Double deriving Show

type Density = Liter -> Kilogram

water, ethanol, honey :: Density
water (Liter l) = Kilogram $ l * 1.0
ethanol (Liter l) = Kilogram $ l * 0.79
honey (Liter l) = Kilogram $ l * 1.4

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
