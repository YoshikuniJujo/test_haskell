{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Canvas.Rendering2d where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.Canvas
import GHC.JS.Mixin.Canvas.FillStrokeStyles qualified as CanvasFillStrokeStyles
import GHC.JS.Mixin.Canvas.Path qualified as CanvasPath
import GHC.JS.Mixin.Canvas.DrawPath qualified as CanvasDrawPath
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import Data.Bool

newtype Context = Context { unContext :: JSVal }

instance JS.Value.IsJSVal Context where toJSVal (Context ctx) = ctx
instance JS.Value.V Context where
	toV = JS.Object.toValue; fromV = JS.Object.fromValue

getContext :: JS.Canvas.H -> IO (Maybe Context)
getContext (JS.Canvas.H cvs) = do
	r <- js_getContext cvs
	pure $ bool (Just $ Context r) Nothing (isNull r)

foreign import javascript "(c => c.getContext('2d'))"
	js_getContext :: JSVal -> IO JSVal

instance CanvasFillStrokeStyles.F Context
instance CanvasPath.P Context
instance CanvasDrawPath.D Context
instance CanvasRect.R Context
