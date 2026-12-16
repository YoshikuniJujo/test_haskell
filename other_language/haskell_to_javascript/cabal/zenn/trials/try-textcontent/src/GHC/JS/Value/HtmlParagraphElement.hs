{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlParagraphElement where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.HtmlElement qualified as JS.HtmlElement

newtype H = H { unH :: JSVal }

instance JS.Value.IsJSVal H where toJSVal (H h) = h
instance JS.Value.V H where
	toV = JS.HtmlElement.toValue; fromV = JS.HtmlElement.fromValue
