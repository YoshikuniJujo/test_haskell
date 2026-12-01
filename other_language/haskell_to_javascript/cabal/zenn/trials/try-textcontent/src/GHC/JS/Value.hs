{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value where

import GHC.JS.Prim
import System.IO.Unsafe (unsafePerformIO)

import Data.Typeable qualified as Tp

data Some = forall v . V v => Some v

class IsJSVal v where
	toJSVal :: v -> JSVal
	toJSValList :: [v] -> JSVal
	toJSValList = unsafePerformIO . fromListRaw . (toJSVal <$>)

class (IsJSVal v, Tp.Typeable v) => V v where
	toV :: v -> Some; fromV :: Some -> Maybe v
	toV = Some; fromV (Some v) = Tp.cast v

fromListRaw :: [JSVal] -> IO JSVal
fromListRaw xs = do
	a <- js_new
	mapM_ (js_push a) xs
	pure a

foreign import javascript "(() => { return Array(); })" js_new :: IO JSVal

foreign import javascript "((a, x) => { a.push(x); })"
	js_push :: JSVal -> JSVal -> IO ()

instance IsJSVal v => IsJSVal [v] where toJSVal = toJSValList
instance (IsJSVal v, Tp.Typeable v) => V [v]

consoleLog :: V v => v -> IO ()
consoleLog o = js_consoleLog $ toJSVal o

foreign import javascript "((v) => { console.log(v); })"
	js_consoleLog :: JSVal -> IO ()

instance IsJSVal Int where toJSVal = toJSInt
instance V Int

instance IsJSVal Char where
	toJSVal = toJSString . (: [])
	toJSValList = (toJSString $!)
instance V Char
