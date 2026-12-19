{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Window qualified as JS.Window
import GHC.JS.Value.HtmlElement.Body qualified as JS.Body
import GHC.JS.Value.HtmlElement.Paragraph qualified as JS.Paragraph
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.Canvas
import GHC.JS.Value.HtmlElement.Canvas.Rendering2d qualified as JS.CanvasRendering2d
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import Control.Concurrent.STM
import Control.Exception
import System.IO

import CalcBall

main :: IO ()
main = do
	bs <- newTVarIO []
	realMain bs `catch` \(e :: JSException) -> print e

realMain :: TVar [(JS.Window.DOMHighResTimeStamp, (Double, Double))] -> IO ()
realMain bs = do
	JS.Value.consoleLog JS.Document.d
	let	b = JS.Body.get JS.Document.d
	JS.Value.consoleLog b
	p <- JS.Paragraph.new JS.Document.d
	JS.Value.consoleLog p
	JS.Node.appendChild b p
	JS.Node.setTextContent p "Hello, bouncing balls!"
	cvs <- JS.Canvas.new JS.Document.d
	JS.Node.appendChild b cvs
	ctx <- maybe (error "no 2D context") id
		<$> JS.CanvasRendering2d.getContext cvs
	JS.Value.consoleLog ctx	
	JS.Canvas.setSize cvs 640 480
	drawFrame cvs
	JS.EventTarget.onPointerDown cvs \x y -> putStrLn "Bouncing balls" >> print (x, y) >> hFlush stdout

drawFrame :: JS.Canvas.H -> IO ()
drawFrame cvs = do
	ctx <- maybe (error "no 2D context") id
		<$> JS.CanvasRendering2d.getContext cvs
	(cw, ch) <- JS.Canvas.getSize cvs
	CanvasRect.stroke ctx 0 0 (fromIntegral cw) (fromIntegral ch)
