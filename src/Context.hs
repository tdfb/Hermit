{-# LANGUAGE OverloadedStrings #-}

-- | How full the model's context is. Servers cut off what doesn't fit, often
-- without saying so.
module Context (estimate, textTokens, warning) where

import Data.Aeson (Value, encode)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)

-- | A rough count: about four bytes to a token.
textTokens :: Text -> Int
textTokens t = B.length (encodeUtf8 t) `div` 4

estimate :: [Value] -> Int
estimate history = fromIntegral (BL.length (encode history)) `div` 4

-- | Something to say once a chat is close to 'size' tokens.
warning :: Int -> Int -> Maybe Text
warning size used
  | used >= size = Just $
      "This chat is bigger than the model's context (" <> shown <> " tokens), so it may not be "
      <> "seeing all of it. Start a new chat, or raise the context length."
  | used * 10 >= size * 8 = Just $
      "This chat fills about " <> T.pack (show (used * 100 `div` size)) <> "% of the model's context ("
      <> shown <> " tokens). Start a new chat soon, or the model will lose part of it."
  | otherwise = Nothing
  where
    shown = if size >= 1024 then T.pack (show (size `div` 1024)) <> "k" else T.pack (show size)
