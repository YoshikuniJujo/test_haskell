{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import qualified MyLib (someFunc)
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.HtmlElement.Body qualified as JS.HtmlBodyElement
import GHC.JS.Value.HtmlElement.Paragraph qualified as JS.HtmlParagraphElement
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.HtmlCanvasElement
import GHC.JS.Value.HtmlElement.Canvas.RenderingContext2d
	qualified as CanvasRenderingContext2d
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import GHC.JS.Mixin.Canvas.FillStrokeStyles qualified as CanvasFillStrokeStyles
import GHC.JS.Mixin.Canvas.DrawPath qualified as CanvasDrawPath
import GHC.JS.Mixin.Canvas.Path qualified as CanvasPath
import GHC.JS.Value.Window qualified as JS.Window
import GHC.JS.Types
import Data.Function

import Data.Maybe
import Types
import CalcBall

main :: IO ()
main = do
  putStrLn "Hello, Haskell!"
  MyLib.someFunc
  JS.Value.consoleLog (123 :: Int)
  JS.Value.consoleLog [123 :: Int, 456, 789]
  JS.Value.consoleLog 'c'
  JS.Value.consoleLog "Hello, typed JavaScript!"
  JS.Value.consoleLog (123.0 :: Double)
  hd <- JS.Document.hasD
  if hd then realMain else putStrLn "no Document"

realMain :: IO ()
realMain = do
	mbd <- JS.HtmlBodyElement.b JS.Document.d
	maybe (putStrLn "no <body>") runBody mbd

runBody :: JS.HtmlBodyElement.B -> IO ()
runBody bd = do
	p <- JS.HtmlParagraphElement.create JS.Document.d
	JS.Node.appendChild bd p
	JS.Node.setTextContent p "Hello, typed JavaScript!"
	cvs <- JS.HtmlCanvasElement.create JS.Document.d
	JS.Node.appendChild bd cvs
	(cw, ch) <- JS.HtmlCanvasElement.size cvs
	print (cw, ch)
	ctx <- fromMaybe (error "No context")
		<$> JS.HtmlCanvasElement.getContext cvs
	JS.Value.consoleLog (ctx :: CanvasRenderingContext2d.R)
	JS.HtmlCanvasElement.setSize cvs 640 480
	(fromIntegral -> cw', fromIntegral -> ch') <-
		JS.HtmlCanvasElement.size cvs
	CanvasRect.stroke ctx 0 0 cw' ch'
	CanvasFillStrokeStyles.setFillRgb ctx 255 0 0
	CanvasDrawPath.begin ctx
	CanvasPath.arc ctx 100 240 50 0 (2 * pi)
	CanvasDrawPath.fill ctx
	JS.Value.consoleLog JS.Window.w
	fix \go -> JS.Window.requestAnimationFrame JS.Window.w \t -> do
		drawFrame ctx t
		go
		pure ()
	pure ()

ball0 :: Ball
ball0 = (0, (500, 300))

drawFrame :: CanvasRenderingContext2d.R -> DomHighResTimeStamp -> IO ()
drawFrame ctx t = case ballPos t ball0 of
	(x, Just y) -> do
		let	(x', y') = fromField (x, y)
		CanvasDrawPath.begin ctx
		CanvasPath.arc ctx x' y' ballRadius 0 (2 * pi)
		CanvasRect.clear ctx 0 0 640 480
		CanvasDrawPath.fill ctx
		if y < 0 then error ("bad: " ++ show y) else pure ()
	_ -> pure ()

fieldHeight :: Double
fieldHeight = 480

ballRadius :: Double
ballRadius = 10

fromField :: Pos -> Pos
fromField (x, y) = (x, fieldHeight - ballRadius - y)

toField :: Pos -> Pos
toField (x, y) = (x, fieldHeight - ballRadius - y)
