{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Object where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import Data.Typeable (cast)
import Data.Lens.Nano.Ops (Nonable(..))
import Data.Lens.Nano.Ops.At (At(..))

-- OBJECT

data O = forall o . JS.Value.V o => O o

instance JS.Value.IsJSVal O where toJSVal (O o) = JS.Value.toJSVal o
instance JS.Value.V O

class JS.Value.V o => IsO o

toValue :: JS.Value.V o => o -> JS.Value.Some
toValue = JS.Value.toV . O

fromValue :: JS.Value.V o => JS.Value.Some -> Maybe o
fromValue v = JS.Value.fromV v >>= \(O o) -> cast o

-- PLAIN OBJECT

data Plain = Plain JSVal

instance JS.Value.IsJSVal Plain where toJSVal (Plain p) = p

instance JS.Value.V Plain where
	toV = toValue
	fromV o = case (fromValue o, isPlainObject o) of
		(Just v, _) -> Just v
		(_, True) -> Just . Plain $ JS.Value.toJSVal o
		_ -> Nothing

isPlainObject :: JS.Value.IsJSVal v => v -> Bool
isPlainObject = js_isPlainObject . JS.Value.toJSVal

foreign import javascript "((v) => isPlainObject(v))"
	js_isPlainObject :: JSVal -> Bool

instance IsO Plain

-- instance Nonable Plain

instance Nonable Plain where nothing = empty; isNon (Plain o) = js_null o

empty :: Plain
empty = Plain js_empty

foreign import javascript "(() => ({}))" js_empty :: JSVal

null :: Plain -> Bool
null (Plain o) = js_null o

foreign import javascript "(o => Reflect.ownKeys(o).length === 0)"
	js_null :: JSVal -> Bool

-- instance At Plain String v

instance JS.Value.V v => At Plain String v where
	getAt = get; setAt = set; deleteAt _ = delete

get :: JS.Value.V v => String -> Plain -> Maybe v
get ky (Plain o) = JS.Value.cast . JS.Value.Other $ js_get o (toJSString ky)

foreign import javascript "((o, k) => o[k])" js_get :: JSVal -> JSVal -> JSVal

set :: JS.Value.IsJSVal v => String -> v -> Plain -> Plain
set ky v (Plain o) = Plain $ js_set o (toJSString ky) (JS.Value.toJSVal v)

foreign import javascript "((o, k, v) => ({ ...o, [k]: v }))"
	js_set :: JSVal -> JSVal -> JSVal -> JSVal

delete :: String -> Plain -> Plain
delete ky (Plain o) = Plain $ js_delete o (toJSString ky)

foreign import javascript
	"((o, k) => { const { [k]: _, ...rest } = o; return rest; })"
	js_delete :: JSVal -> JSVal -> JSVal
