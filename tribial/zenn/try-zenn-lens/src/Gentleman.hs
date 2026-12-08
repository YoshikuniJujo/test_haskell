{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Gentleman where

import Data.ByteString qualified as BS

data Message = TextMessage String | AudioMessage BS.ByteString deriving Show

gentleman :: String -> String
gentleman (c : cs) = c : gentleman cs
gentleman ('g' : 'r' : 'a' : cs) = "gre" ++ gentleman cs
gentleman (c : cs) = c : gentleman cs
