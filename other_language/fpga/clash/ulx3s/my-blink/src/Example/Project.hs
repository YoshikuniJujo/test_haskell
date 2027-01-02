-- @createDomain@ below generates a warning about orphan instances, but we like
-- our code to be warning-free.
{-# OPTIONS_GHC -Wno-orphans #-}

module Example.Project where

import Clash.Prelude

-- Create a domain with the frequency of your input clock. For this example we used
-- 25 MHz.
createDomain vSystem{vName="Dom25", vPeriod=hzToPeriod 25e6}

-- | @topEntity@ is Clash@s equivalent of @main@ in other programming languages.
-- Clash will look for it when compiling "Example.Project" and translate it to
-- HDL. While polymorphism can be used freely in Clash projects, a @topEntity@
-- must be monomorphic and must use non- recursive types. Or, to put it
-- hand-wavily, a @topEntity@ must be translatable to a static number of wires.
--
-- Top entities must be monomorphic, meaning we have to specify all type variables.
-- In this case, we are using the @Dom25@ domain, which we created with @createDomain@
-- and we are using 8-bit vectors numbers.
topEntity ::
  Clock Dom25 ->
  Signal Dom25 (BitVector 7) ->
  Signal Dom25 (BitVector 8)
topEntity = exposeClock accum

-- To specify the names of the ports of our top entity, we create a @Synthesize@ annotation.
{-# ANN topEntity
  (Synthesize
    { t_name = "accum"
    , t_inputs = [ PortName "clk_25mhz"
                 , PortName "btn"
                 ]
    , t_output = PortName "led"
    }) #-}

-- Make sure GHC does not apply any optimizations to the boundaries of the design.
-- For GHC versions 9.2 or older, use: {-# NOINLINE topEntity #-}
{-# OPAQUE topEntity #-}

-- | A simple accumulator that works on unsigned numbers of any size.
-- It has hidden clock, reset, and enable signals.
accum ::
  (KnownNat n) =>
  Signal dom (BitVector 7) ->
  Signal dom (BitVector n)
accum btn = -- pure 0b1011_0100
	resize <$> btn

{-
mealy accumT 0
 where
  accumT s i = (s + i, s)
  -}
