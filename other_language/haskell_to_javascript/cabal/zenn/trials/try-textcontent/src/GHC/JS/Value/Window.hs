{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Window where

import GHC.JS.Prim
import GHC.JS.Foreign.Callback

-- import Data.Word
import Data.Int

type DOMHighResTimeStamp = Double

requestAnimationFrame :: (DOMHighResTimeStamp -> IO ()) -> IO Int32
requestAnimationFrame lsn =
	js_requestAnimationFrame =<< syncCallback1 ContinueAsync (lsn . fromJSDouble)

foreign import javascript "(lsn => requestAnimationFrame(lsn))"
	js_requestAnimationFrame :: Callback (JSVal -> IO ()) -> IO Int32

foreign import javascript "(x => x)" toJSDouble :: Double -> JSVal
foreign import javascript "(x => x)" fromJSDouble :: JSVal -> Double
