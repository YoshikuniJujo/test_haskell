{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement where

import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Element as JS.Element
import Data.Typeable (cast)

data H = forall h . JS.Value.V h => H h

instance JS.Value.IsJSVal H where toJSVal (H h) = JS.Value.toJSVal h
instance JS.Value.V H where
	toV = JS.Element.toValue; fromV = JS.Element.fromValue

class JS.Element.IsE h => IsH h

toValue :: JS.Value.V h => h -> JS.Value.Some
toValue = JS.Value.toV . H

fromValue :: JS.Value.V h => JS.Value.Some -> Maybe h
fromValue v = JS.Value.fromV v >>= \(H h) -> cast h
