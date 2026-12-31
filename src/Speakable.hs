{-# LANGUAGE OverloadedStrings #-}

-- | A reply as it should be read aloud: the words, without the Markdown, code,
-- web addresses or emoji.
module Speakable (speakable) where

import CMarkGFM
import Data.Char
import Data.Text (Text)
import qualified Data.Text as T

speakable :: Text -> Text
speakable = tidy . said . commonmarkToNode [] [extTable, extStrikethrough, extAutolink]
  where
    said (Node _ kind kids) = case kind of
      TEXT t -> t
      CODE t -> t
      CODE_BLOCK _ _ -> ""
      HTML_BLOCK _ -> ""
      HTML_INLINE _ -> ""
      IMAGE _ _ -> ""
      SOFTBREAK -> "\n"
      LINEBREAK -> "\n"
      PARAGRAPH -> inside <> "\n"
      HEADING _ -> inside <> "\n"
      TABLE_CELL -> inside <> ", "
      TABLE_ROW -> inside <> "\n"
      _ -> inside
      where inside = T.concat (map said kids)
    tidy = T.unlines . filter (not . T.null) . map line . T.lines
    line = T.dropWhileEnd (== ',') . T.strip . T.unwords . filter (not . address) . T.words
         . T.filter (\c -> generalCategory c `notElem` [OtherSymbol, Surrogate])
    address w = any (`T.isInfixOf` w) ["http://", "https://"]
