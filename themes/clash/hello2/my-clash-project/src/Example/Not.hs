module Example.Not where

import Clash.Prelude

topEntity :: Signal System (BitVector 4) -> Signal System (BitVector 4)
topEntity = fmap complement
