{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE GADTs #-}
-- {-# LANGUAGE ExistentialQuantification, GADTs #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Lib where

someFunc :: IO ()
someFunc = putStrLn "someFunc"

data Proc m r = forall s . Req (m s) (s -> Proc m r) | Done r

instance Functor (Proc m) where
	f `fmap` (Req c n) = Req c \s -> f `fmap` n s
	f `fmap` Done r = Done $ f r

instance Applicative (Proc m) where
	pure = Done
	mf <*> p = mf `bind` \f -> f <$> p

instance Monad (Proc m) where
	(>>=) = bind

bind :: Proc m a -> (a -> Proc m b) -> Proc m b
Req c n `bind` f = Req c \s -> n s `bind` f
Done r `bind` f = f r

runM :: Monad m => Proc m r -> m r
runM (Req c n) = c >>= runM . n
runM (Done r) = pure r

data Cmd a where
	GetInt :: Cmd Int
	PutInt :: Int -> Cmd ()
	PutString :: String -> Cmd ()

example :: Proc Cmd ()
example = do
	lift $ PutString "Hello, "
	lift $ PutString "world!\n"
	n <- lift GetInt
	lift . PutInt $ n + 321

runCmd :: Proc Cmd r -> IO r
runCmd (Req GetInt n) = runCmd . n =<< read <$> getLine
runCmd (Req (PutInt i) n) = runCmd . n =<< print i
runCmd (Req (PutString s) n) = runCmd . n =<< putStr s
runCmd (Done r) = pure r

lift :: m a -> Proc m a
lift x = Req x Done
