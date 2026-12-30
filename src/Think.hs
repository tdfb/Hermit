{-# LANGUAGE OverloadedStrings #-}

-- | Some servers put a reasoning model's thoughts inside the reply itself,
-- between <think> tags.
module Think (splitThink) where

import Data.Text (Text)
import qualified Data.Text as T

-- | (thoughts, answer). Only a tag at the very start counts.
splitThink :: Text -> (Text, Text)
splitThink raw = case T.stripPrefix "<think>" (T.stripStart raw) of
  Nothing -> ("", raw)
  Just rest ->
    let (thought, after) = T.breakOn "</think>" rest
    in (T.strip thought, T.stripStart (T.drop (T.length "</think>") after))
