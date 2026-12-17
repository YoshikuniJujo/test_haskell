module GHC.JS.Value.HtmlElement.Canvas.Rendering2d where

import GHC.JS.Prim

newtype Context = Context { unContext :: JSVal }

-- getContext
-- c => c.getContext("2d")
