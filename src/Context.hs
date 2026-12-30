{-# LANGUAGE OverloadedStrings #-}

-- | How full the model's context is. Servers cut off what doesn't fit, often
-- without saying so.
module Context (estimate, textTokens, describe) where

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

-- | What hovering over the ring says: how full the context is, and a warning
-- once it is close to 'size' tokens.
describe :: Int -> Int -> Text
describe size used
  | used >= size =
      "This chat is bigger than the model's context (" <> count size <> " tokens), so it may not be "
      <> "seeing all of it. Start a new chat, or raise the context length."
  | used * 10 >= size * 8 =
      filled <> " Start a new chat soon, or the model will lose part of it."
  | otherwise = filled
  where
    filled = "This chat fills about " <> number (used * 100 `div` size) <> "% of the model's context ("
             <> count size <> " tokens)."
    count n = if n >= 1024 then number (n `div` 1024) <> "k" else number n
    number = T.pack . show
