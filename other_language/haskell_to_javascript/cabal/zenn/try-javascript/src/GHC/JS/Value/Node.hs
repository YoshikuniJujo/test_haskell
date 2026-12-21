{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Node where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import Control.Monad

class JS.EventTarget.IsE n => IsN n

appendChild :: (IsN np, IsN nc) => np -> nc -> IO ()
appendChild (JS.Value.toJSVal -> np) (JS.Value.toJSVal -> nc) =
	void $ js_appendChild np nc

foreign import javascript "((p, c) => p.appendChild(c))"
	js_appendChild :: JSVal -> JSVal -> IO JSVal

setTextContent :: IsN n => n -> String -> IO ()
setTextContent (JS.Value.toJSVal -> n) (JS.Value.toJSVal -> t) =
	void $ js_setTextContent n t

foreign import javascript "((n, t) => n.textContent = t)"
	js_setTextContent :: JSVal -> JSVal -> IO JSVal
