{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value (
	V(..), IsJSVal(..), Some(..), Other(..), cast, consoleLog
) where

import GHC.JS.Prim
import Data.Typeable qualified as Tp
import System.IO.Unsafe (unsafePerformIO)

data Some = forall v . V v => Some v

instance IsJSVal Some where toJSVal (Some v) = toJSVal v

class IsJSVal v where
	toJSVal :: v -> JSVal
	toJSValList :: [v] -> JSVal
	toJSValList = unsafePerformIO . fromListRaw . (toJSVal <$>)

class (IsJSVal v, Tp.Typeable v) => V v where
	toV :: v -> Some; fromV :: Some -> Maybe v
	toV = Some; fromV (Some v) = Tp.cast v

fromListRaw :: [JSVal] -> IO JSVal
fromListRaw xs = do a <- js_empty; a <$ js_push a `mapM_` xs

foreign import javascript "(() => { return []; })" js_empty :: IO JSVal

foreign import javascript "((a, x) => { a.push(x); })"
	js_push :: JSVal -> JSVal -> IO ()

instance IsJSVal v => IsJSVal [v] where toJSVal = toJSValList
instance (IsJSVal v, Tp.Typeable v) => V [v]

cast :: (V v1, V v2) => v1 -> Maybe v2
cast = fromV . toV

consoleLog :: V v => v -> IO ()
consoleLog o = js_consoleLog $ toJSVal o

foreign import javascript "((v) => { console.log(v); })"
	js_consoleLog :: JSVal -> IO ()

instance IsJSVal Int where toJSVal = toJSInt
instance V Int where
	fromV (Some v) = case (Tp.cast v, isSafeInteger v) of
		(Just n, _) -> Just n
		(_, True) -> Just . fromJSInt $ toJSVal v
		_ -> Nothing

isSafeInteger :: IsJSVal v => v -> Bool
isSafeInteger = js_isSafeInteger . toJSVal

foreign import javascript "(n => Number.isSafeInteger(n))"
	js_isSafeInteger :: JSVal -> Bool

instance IsJSVal Char where
	toJSVal = toJSString . (: ""); toJSValList = (toJSString $!)

instance V Char

data Other = Other JSVal

instance IsJSVal Other where toJSVal (Other o) = o
instance V Other
