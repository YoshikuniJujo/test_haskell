{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Error where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import Control.Exception

newtype E = E { unE :: JSVal }

instance JS.Value.IsJSVal E where toJSVal (E e) = e
instance JS.Value.V E

instance Exception E
instance Show E where show _ = "JavaScript exception"

foreign import javascript "(() => new Error('dummy error'))"
	js_newDummy :: IO JSVal

newDummy :: IO E
newDummy = E <$> js_newDummy

foreign import javascript "(() => { throw new Error('Oh! gosh'); })"
	js_ohGosh :: IO ()
