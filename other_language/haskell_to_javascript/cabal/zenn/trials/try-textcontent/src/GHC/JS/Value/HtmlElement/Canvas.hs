{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Canvas where

import GHC.JS.Prim

import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.Element qualified as JS.Element
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement
import Data.Word

newtype H = H { unH :: JSVal }

instance JS.Value.IsJSVal H where toJSVal (H h) = h

instance JS.Value.V H where
	toV = JS.HtmlElement.toValue; fromV = JS.HtmlElement.fromValue

instance JS.Object.IsO H
instance JS.EventTarget.IsE H
instance JS.Node.IsN H
instance JS.Element.IsE H
instance JS.HtmlElement.IsH H

new :: JS.Document.D -> IO H
new = (H <$>) . js_new . JS.Document.unD

foreign import javascript "(d => d.createElement('canvas'))"
	js_new :: JSVal -> IO JSVal

setSize :: H -> Word32 -> Word32 -> IO ()
setSize (H c) w h = js_setSize c w h

foreign import javascript "((c, w, h) => { c.width = w; c.height = h; })"
	js_setSize :: JSVal -> Word32 -> Word32 -> IO ()

getSize :: H -> IO (Word32, Word32)
getSize (H h) = (,) <$> js_width h <*> js_height h

foreign import javascript "(c => c.width)" js_width :: JSVal -> IO Word32
foreign import javascript "(c => c.height)" js_height :: JSVal -> IO Word32
