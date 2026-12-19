{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Performance where

import GHC.JS.Prim
import GHC.JS.Types

newtype P = P { unP :: JSVal }

p :: P
p = P js_performance

foreign import javascript "(() => performance)" js_performance :: JSVal

now :: P -> IO DOMHighResTimeStamp
now (P p) = js_now p

foreign import javascript "(p => performance.now())"
	js_now :: JSVal -> IO DOMHighResTimeStamp
