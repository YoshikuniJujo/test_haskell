{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Body where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.Element qualified as JS.Element
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement

newtype H = H { unH :: JSVal }

instance JS.Value.IsJSVal H where toJSVal (H h) = h
instance JS.Value.V H where
	toV = JS.HtmlElement.toValue; fromV = JS.HtmlElement.fromValue

instance JS.Object.IsO H
instance JS.EventTarget.IsE H
instance JS.Node.IsN H
instance JS.Element.IsE H
instance JS.HtmlElement.IsH H

get :: JS.Document.D -> H
get (JS.Document.D d) = H $ js_get d

foreign import javascript "(d => d.body)" js_get :: JSVal -> JSVal
