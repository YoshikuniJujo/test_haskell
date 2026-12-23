{-# LANGUAGE TemplateHaskell #-}

module Example.TestBench where

import Clash.Prelude
import Clash.Explicit.Testbench
import Example.Project

testBench :: Signal Dom50 Bool
testBench = done
	where
	testInput = stimuliGenerator clk rst
		$(listToVecTH [1, 2, 3, 4 :: Unsigned 8])
	expected = $(listToVecTH [0, 1, 3, 6 :: Unsigned 8])

	done = outputVerifier' clk rst expected
		(topEntity clk rst en testInput)
	clk = tbClockGen (not <$> done)
	rst = resetGen
	en = enableGen
