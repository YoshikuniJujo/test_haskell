{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Main (main) where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import GHC.JS.Value.Symbol qualified as JS.Symbol
import GHC.JS.Value.Error qualified as JS.Error
import GHC.JS.Value.Object qualified as JS.Object
import GHC.JS.Value.Node qualified as JS.Node
import GHC.JS.Value.Document qualified as JS.Document
import GHC.JS.Value.EventTarget qualified as JS.EventTarget
import GHC.JS.Value.Window qualified as JS.Window
import GHC.JS.Value.HtmlElement.Body qualified as JS.HtmlBodyElement
import GHC.JS.Value.HtmlElement.Paragraph qualified as JS.HtmlParagraphElement
import GHC.JS.Value.HtmlElement.Canvas qualified as JS.HtmlCanvasElement
import GHC.JS.Value.HtmlElement.Canvas.Rendering2d qualified as JS.Canvas.Rendering2d
import GHC.JS.Mixin.Canvas.FillStrokeStyles qualified as CanvasFillStrokeStyles
import GHC.JS.Mixin.Canvas.Path qualified as CanvasPath
import GHC.JS.Mixin.Canvas.DrawPath qualified as CanvasDrawPath
import GHC.JS.Mixin.Canvas.Rect qualified as CanvasRect
import GHC.JS.Mixin.WindowOrWorkerGlobalScope qualified as WindowOrWorkerGlobalScope
import Control.Exception
import Data.Function
import Data.Maybe
import Data.Text qualified as T

import CheckNanoLens

import System.IO

-- import Lens.Micro ((.~))

import Data.Lens.Nano.Ops
import Data.Lens.Nano.Ops.At

foreign import javascript "(() => console.log('foobar'))" foobar :: IO ()

foreign import javascript
	"((c) => { a = { b: 123, c: 456 }; d = { ...a, [c]: 789 }; console.log(d); })"
	baz :: JSVal -> IO ()

foreign import javascript "(() => { foo(); })" js_foo :: IO ()
foreign import javascript "(() => { return isPlainObject(123); })" is123Plain :: Bool
foreign import javascript "(() => { return isPlainObject({}); })" isEmptyPlain :: Bool

main :: IO ()
main = do
	putStrLn "Hello, Haskell!"
	foobar
	JS.Value.consoleLog (123 :: Int)
	JS.Value.consoleLog [123 :: Int, 456, 789]
	JS.Value.consoleLog 'c'
	JS.Value.consoleLog "Hello"
	JS.Value.consoleLog ["Hello", "World"]
	baz $ toJSString "c"
	baz $ toJSString "d"
	JS.Value.consoleLog JS.Object.empty
	js_foo
	print is123Plain
	print isEmptyPlain
	putStrLn "### TRY LENS ###"
	let	foo = JS.Object.empty & at "foo" . non .~ "bar"
		hoge =JS.Object.empty & at "hoge" . non .~ foo
		piyo = JS.Object.empty & at "piyo" . def 0 .~ (123 :: Int)
	JS.Value.consoleLog foo
	JS.Value.consoleLog @JS.Value.String $ foo ^. at "foo" . non
	JS.Value.consoleLog @T.Text $ foo ^. at "foo" . def (T.pack "")
	JS.Value.consoleLog @JS.Value.String $ foo ^. at "baz" . non
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.Other) $ foo ^. at "baz"
	putStrLn "HERE"
	JS.Value.consoleLog hoge
	JS.Value.consoleLog @JS.Value.Other
		. fromJust $ hoge ^. (at "hoge" . non @JS.Object.Plain . at "foo")
	JS.Value.consoleLog piyo
	putStrLn "### HERE ###"
	JS.Value.consoleLog @Int $ view (at "piyo" . def 0) piyo
	print sampleView
	print sampleSet
	print sampleDelete
	maybe (pure ()) (JS.Value.consoleLog @JS.Value.String) $ view (at "foo") foo
	JS.Value.consoleLog $ set (at "foo") (Just "hello") foo
	JS.Value.consoleLog $ set (at "happy") (Just "hello") foo
	JS.Value.consoleLog $ set (at "foo") (Nothing :: Maybe String) foo
	JS.Value.consoleLog hoge
	JS.Value.consoleLog piyo
	catch (throwIO =<< JS.Error.newDummy) (\(e :: JS.Error.E) -> JS.Value.consoleLog e)
	putStrLn "END"
	JS.Value.consoleLog JS.Symbol.failure
	JS.Value.consoleLog JS.Symbol.success
	JS.Value.consoleLog =<< JS.Symbol.new "foobar"
	print $ JS.Symbol.failure == JS.Symbol.success
	print $ JS.Symbol.success == JS.Symbol.success
	JS.Error.js_ohGosh `catch` \(e :: JSException) -> print (displayException e)
	do		JS.Value.consoleLog JS.Document.d
			let	b = JS.HtmlBodyElement.get JS.Document.d
			p <- JS.HtmlParagraphElement.new JS.Document.d
			JS.Value.consoleLog p
			JS.Node.appendChild b p
			JS.Node.setTextContent p "Hello, JavaScript backend"
			cvs <- JS.HtmlCanvasElement.new JS.Document.d
			JS.Node.appendChild b cvs
			JS.HtmlCanvasElement.setSize cvs 640 480
			ctx <- maybe (error "no 2D context") id
				<$> JS.Canvas.Rendering2d.getContext cvs
			CanvasRect.fill ctx 50 50 200 200
			JS.EventTarget.onPointerDown cvs \x y -> print (x, y) >> hFlush stdout
			JS.Value.consoleLog ctx
			(cw, ch) <- JS.HtmlCanvasElement.getSize cvs
			CanvasRect.stroke ctx 0 0 (fromIntegral cw) (fromIntegral ch)
			CanvasFillStrokeStyles.setFillRgb ctx 0xff 0 0
			CanvasDrawPath.beginPath ctx
			CanvasPath.rect ctx 100 100 200 200
			CanvasDrawPath.fill ctx
			CanvasFillStrokeStyles.setFillRgb ctx 0 0x7f 0
			CanvasDrawPath.beginPath ctx
			CanvasPath.arc ctx 350 350 50 0 (2 * pi) False
			CanvasDrawPath.fill ctx
			CanvasFillStrokeStyles.setFillRgb ctx 0xef 0xef 0
			fix \go -> JS.Window.requestAnimationFrame JS.Window.w $ \t -> do
				CanvasRect.clear ctx 1 400 (fromIntegral cw - 2) 20
				CanvasRect.fill ctx 50 400 (250 * (1 - cos (t / 1000))) 20
				go
				pure ()
			WindowOrWorkerGlobalScope.setInterval
				JS.Window.w (putStrLn "foobar" >> hFlush stdout) 2000
			pure ()
		`catch` (\(e :: JSException) -> print (displayException e))
	putStrLn "TRUE END"
