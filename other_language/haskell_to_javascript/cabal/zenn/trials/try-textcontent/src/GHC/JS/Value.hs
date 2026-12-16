{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value (
	V(..), IsJSVal(..), Some(..), Other(..), cast, consoleLog,
	String
) where

import Prelude hiding (String)
import Prelude qualified as P

import GHC.JS.Prim
import Data.Typeable qualified as Tp
import Data.Text qualified as T
import System.IO.Unsafe (unsafePerformIO)

import Data.Lens.Nano.Ops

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

data String = String P.String

instance IsJSVal String where toJSVal (String s) = toJSString s
instance V String where
	fromV (Some v) = case (Tp.cast v, isString v) of
		(Just s, _) -> Just $ String s
		(_, True) -> Just . String . fromJSString $ toJSVal v
		_ -> Nothing

isString :: IsJSVal v => v -> Bool
isString = js_isString . toJSVal

foreign import javascript "(s => { console.log(typeof s === 'string'); return typeof s === 'string' })"
	js_isString :: JSVal -> Bool

instance Nonable String where
	nothing = String ""; isNon (String s) = null s

instance IsJSVal T.Text where toJSVal = toJSString . T.unpack
instance V T.Text where
	fromV (Some v) = case (Tp.cast v, isString v) of
		(Just s, _) -> Just $ T.pack s
		(_, True) -> Just . T.pack . fromJSString $ toJSVal v
		_ -> Nothing
