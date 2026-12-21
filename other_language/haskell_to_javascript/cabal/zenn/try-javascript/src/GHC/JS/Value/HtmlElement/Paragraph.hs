{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Paragraph where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Element qualified as JS.Element
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement

newtype P = P { unP :: JSVal }

instance JS.Value.IsV P where toJSVal = unP
instance JS.Object.IsO P
instance JS.EventTarget.IsE P
instance JS.Node.IsN P
instance JS.Element.IsE P
instance JS.HtmlElement.IsH P

create :: JS.Document.D -> IO P
create (JS.Value.toJSVal -> d) = P <$> js_create d

foreign import javascript "(d => d.createElement('p'))"
	js_create :: JSVal -> IO JSVal
