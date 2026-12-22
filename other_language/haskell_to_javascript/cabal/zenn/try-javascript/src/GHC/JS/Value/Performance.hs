{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}

module GHC.JS.Value.Performance where

import GHC.JS.Prim
import GHC.JS.Types
import GHC.JS.Value qualified as JS.Value

newtype P = P { unP :: JSVal }

instance JS.Value.IsV P where toJSVal = unP

p :: P
p = P js_p

foreign import javascript "(() => performance)" js_p :: JSVal

now :: P -> IO DomHighResTimeStamp
now (JS.Value.toJSVal -> p) = js_now p

foreign import javascript "(p => p.now())" js_now :: JSVal -> IO DomHighResTimeStamp
