{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wall -fno-warn-tabs #-}

module Gentleman where

import Data.ByteString qualified as BS
import VanLaarhovenLens

data Message = TextMessage String | AudioMessage BS.ByteString deriving Show

gentleman :: String -> String
gentleman "" = ""
gentleman ('g' : 'r' : 'a' : cs) = "gre" ++ gentleman cs
gentleman (c : cs) = c : gentleman cs

textMessage :: VLPrism' Message String
textMessage =
	vlprism (\case TextMessage tm -> Right tm; m -> Left m) TextMessage
