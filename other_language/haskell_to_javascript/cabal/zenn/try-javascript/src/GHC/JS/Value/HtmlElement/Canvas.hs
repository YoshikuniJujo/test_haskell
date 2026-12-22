{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Canvas where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Element qualified as JS.Element
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement
import Data.Word

newtype C = C { unC :: JSVal }

instance JS.Value.IsV C where toJSVal = unC
instance JS.Object.IsO C
instance JS.EventTarget.IsE C
instance JS.Node.IsN C
instance JS.Element.IsE C
instance JS.HtmlElement.IsH C

create :: JS.Document.D -> IO C
create (JS.Value.toJSVal -> d) = C <$> js_create d

foreign import javascript "(d => d.createElement('canvas'))"
	js_create :: JSVal -> IO JSVal

size :: C -> IO (Word32, Word32)
size (JS.Value.toJSVal -> c) = (,) <$> js_width c <*> js_height c

foreign import javascript "(c => c.width)" js_width :: JSVal -> IO Word32
foreign import javascript "(c => c.height)" js_height :: JSVal -> IO Word32

class Context c where getContext :: C -> IO (Maybe c)

setSize :: C -> Word32 -> Word32 -> IO ()
setSize (JS.Value.toJSVal -> c) w h = js_setWidth c w >> js_setHeight c h

foreign import javascript "((c, w) => c.width = w)"
	js_setWidth :: JSVal -> Word32 -> IO ()
foreign import javascript "((c, h) => c.height = h)"
	js_setHeight :: JSVal -> Word32 -> IO ()
