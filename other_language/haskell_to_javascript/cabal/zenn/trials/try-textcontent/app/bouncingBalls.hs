{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Types
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Performance qualified as JS.Performance
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Window qualified as JS.Window
import GHC.JS.Value.HtmlElement.Body qualified as JS.Body
import GHC.JS.Value.HtmlElement.Paragraph qualified as JS.Paragraph
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.Canvas
import GHC.JS.Value.HtmlElement.Canvas.Rendering2d qualified as JS.CanvasRendering2d
import GHC.JS.Mixin.WindowOrWorkerGlobalScope qualified as JS.Window
import GHC.JS.Mixin.Canvas.FillStrokeStyles qualified as CanvasFillStrokeStyles
import GHC.JS.Mixin.Canvas.Path qualified as CanvasPath
import GHC.JS.Mixin.Canvas.DrawPath qualified as CanvasDrawPath
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import Control.Monad
import Control.Concurrent.STM
import Control.Exception
import Data.Foldable
import Data.Function
import Data.Maybe
import System.IO

import Types
import CalcBall

main :: IO ()
main = do
	bs <- newTVarIO []
	realMain bs `catch` \(e :: JSException) -> print e

initialize :: IO (JS.Canvas.H, Double, Double)
initialize = do
	JS.Value.consoleLog JS.Document.d
	let	b = JS.Body.get JS.Document.d
	JS.Value.consoleLog b
	p <- JS.Paragraph.new JS.Document.d
	JS.Value.consoleLog p
	JS.Node.appendChild b p
	JS.Node.setTextContent p "Hello, bouncing balls!"
	cvs <- JS.Canvas.new JS.Document.d
	JS.Canvas.setSize cvs 640 480
	(cw, ch) <- JS.Canvas.getSize cvs
	(cvs, fromIntegral cw, fromIntegral ch) <$ JS.Node.appendChild b cvs

addBall :: TVar Balls -> DOMHighResTimeStamp -> Double -> Double -> STM ()
addBall bs t x y = modifyTVar bs ((t, (x, y)) :)

addBall' :: TVar Balls -> Ball -> STM ()
addBall' bs b = modifyTVar bs (b :)

realMain :: TVar Balls -> IO ()
realMain bs = do
	(cvs, w, h) <- initialize
	ctx <- maybe (error "no 2D context") id
		<$> JS.CanvasRendering2d.getContext cvs
	CanvasFillStrokeStyles.setFillRgb ctx 0xff 0 0
	drawFrame ctx w h
	drawBallAt ctx h 0 0
	CanvasDrawPath.fill ctx
	onSpawnBall cvs 10 \b -> do
		atomically $ addBall' bs b
		print =<< atomically (readTVar bs)
		hFlush stdout
	fix \go -> void $ JS.Window.requestAnimationFrame JS.Window.w $ \t -> do
		drawBalls ctx w h t bs
		go
	flip (JS.Window.setInterval JS.Window.w) 2000
		$ atomically . modifyTVar bs . filter . isAlive =<< JS.Performance.now JS.Performance.p
	pure ()

onSpawnBall :: JS.Canvas.H -> Double -> (Ball -> IO ()) -> IO ()
onSpawnBall cvs sz f = do
	(_, ch) <- JS.Canvas.getSize cvs
	JS.EventTarget.onPointerDown cvs \x y -> do
		t <- JS.Performance.now JS.Performance.p
		f (t, (x, fromIntegral ch - y - sz))

drawFrame :: JS.CanvasRendering2d.Context -> Double -> Double -> IO ()
drawFrame ctx w h = CanvasRect.stroke ctx 0 0 w h

drawBallAt :: JS.CanvasRendering2d.Context -> Double -> Double -> Double -> IO ()
drawBallAt c h x y = do
	CanvasPath.moveTo c (x + 10) y
	drawCircle c x (h - y - 10) 10

drawCircle :: JS.CanvasRendering2d.Context -> Double -> Double -> Double -> IO ()
drawCircle c x y r = CanvasPath.arc c x y r 0 (2 * pi) False

drawBalls :: JS.CanvasRendering2d.Context -> Double -> Double -> Double -> TVar Balls -> IO ()
drawBalls ctx w h t vbs = do
	bs <- atomically $ readTVar vbs
	CanvasDrawPath.beginPath ctx
	for_ bs \b -> do
		let	(x, my) = ballPos t b
		drawBallAt  ctx h x (fromMaybe 0 my)
	CanvasRect.clear ctx 0 0 w h
	CanvasDrawPath.fill ctx

isAlive :: Double -> Ball -> Bool
isAlive t b = isJust . snd $ ballPos t b
