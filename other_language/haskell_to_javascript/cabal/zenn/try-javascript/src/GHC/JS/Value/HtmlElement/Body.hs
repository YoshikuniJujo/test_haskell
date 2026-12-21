{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Body where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Element qualified as JS.Element
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement

newtype B = B { unB :: JSVal }

instance JS.Value.IsV B where toJSVal = unB
instance JS.Object.IsO B
instance JS.EventTarget.IsE B
instance JS.Node.IsN B
instance JS.Element.IsE B
instance JS.HtmlElement.IsH B

b :: JS.Document.D -> IO (Maybe B)
b (JS.Value.toJSVal -> d) = do
	c <- js_b d
	if js_isNull c
		then pure Nothing
		else pure . Just $ B c

foreign import javascript "(d => d.body)" js_b :: JSVal -> IO JSVal

foreign import javascript "(b => b === null)" js_isNull :: JSVal -> Bool
