{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MultiParamTypeClasses, TypeSynonymInstances, FlexibleInstances #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module GHC.JS.Value.Object where

import GHC.JS.Prim
import GHC.JS.Value qualified as JS.Value
import Data.Typeable (cast)
import Data.Functor.Const
import Data.Functor.Identity
import Data.Function
import Data.Maybe
-- import Lens.Micro hiding (at, set, lens)

-- import Data.Lens.Nano.Types
-- import Data.Lens.Nano.Build
import Data.Lens.Nano.Ops.At


data O = forall o . JS.Value.V o => O o

instance JS.Value.IsJSVal O where toJSVal (O o) = JS.Value.toJSVal o
instance JS.Value.V O

class JS.Value.V o => IsO o

toValue :: JS.Value.V o => o -> JS.Value.Some
toValue = JS.Value.toV . O

fromValue :: JS.Value.V o => JS.Value.Some -> Maybe o
fromValue v = JS.Value.fromV v >>= \(O o) -> cast o

data Plain = Plain JSVal

instance JS.Value.IsJSVal Plain where toJSVal (Plain p) = p

instance JS.Value.V Plain where
	toV = toValue
	fromV o = case (fromValue o, isPlainObject o) of
		(Just v, _) -> Just v
		(_, True) -> Just . Plain $ JS.Value.toJSVal o
		_ -> Nothing

instance IsO Plain

empty :: Plain
empty = Plain js_empty

foreign import javascript "(() => ({}))" js_empty :: JSVal

get :: JS.Value.V v => String -> Plain -> Maybe v
get ky (Plain o) = JS.Value.cast . JS.Value.Other $ js_get o (toJSString ky)

foreign import javascript "((o, k) => o[k])" js_get :: JSVal -> JSVal -> JSVal

set :: JS.Value.IsJSVal v => String -> v -> Plain -> Plain
set ky v (Plain o) = Plain $ js_set o (toJSString ky) (JS.Value.toJSVal v)

foreign import javascript "((o, k, v) => ({ ...o, [k]: v }))"
	js_set :: JSVal -> JSVal -> JSVal -> JSVal

delete :: String -> Plain -> Plain
delete ky (Plain o) = Plain $ js_delete o (toJSString ky)

instance JS.Value.V v => At Plain String v where
	getAt = get; setAt = set; deleteAt _ = delete

foreign import javascript "((o, k) => { const { [k]: _, ...rest } = o; return rest; })"
	js_delete :: JSVal -> JSVal -> JSVal

isPlainObject :: JS.Value.IsJSVal v => v -> Bool
isPlainObject = js_isPlainObject . JS.Value.toJSVal

foreign import javascript "((v) => isPlainObject(v))"
	js_isPlainObject :: JSVal -> Bool

type Lens s t a b = forall f . Functor f => L f a b -> L f s t

type L f a b = a -> f b

lens :: (s -> a) -> (b -> s -> t) -> Lens s t a b
lens gt st = \f s -> (`st` s) <$> f (gt s)

at' :: JS.Value.V v => String -> Lens Plain Plain (Maybe v) v
at' k = lens (get k) (set k)

get' :: Lens s t a b -> s -> a
get' l = getConst . l Const

set' :: Lens s t a b -> b -> s -> t
set' l x = runIdentity . l (const $ Identity x)

get2 :: JS.Value.V v => String -> Plain -> Maybe v
-- get2 k = get' $ at k
get2 k = (^. at' k)

(^.) :: s -> Lens s t a b -> a
(^.) s l = getConst $ l Const s

set2 :: JS.Value.V b => String -> b -> Plain -> Plain
-- set2 k = set' $ at' k
set2 k v s = s & (at' k) .~ v -- set' (at k) v s

(.~) :: Lens s t a b -> b -> s -> t
(.~) l v s = runIdentity $ l (const $ Identity v) s

def :: a -> Lens (Maybe a) b a b
def d = (. fromMaybe d)
