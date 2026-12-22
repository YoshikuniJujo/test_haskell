{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.HtmlElement.Canvas.RenderingContext2d where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.HtmlCanvasElement
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import GHC.JS.Mixin.Canvas.FillStrokeStyles qualified as CanvasFillStrokeStyles
import GHC.JS.Mixin.Canvas.DrawPath qualified as CanvasDrawPath
import GHC.JS.Mixin.Canvas.Path qualified as CanvasPath

newtype R = R { unR :: JSVal }

instance JS.Value.IsV R where toJSVal = unR
instance JS.Object.IsO R

instance JS.HtmlCanvasElement.Context R where
	getContext (JS.Value.toJSVal -> c) = do
		ctx <- js_getContext2d c
		pure if isNull ctx then Nothing else Just $ R ctx

foreign import javascript "(c => c.getContext('2d'))"
	js_getContext2d :: JSVal -> IO JSVal

instance CanvasRect.R R

instance CanvasFillStrokeStyles.F R

instance CanvasDrawPath.D R
instance CanvasPath.P R
