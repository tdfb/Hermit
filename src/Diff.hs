{-# LANGUAGE OverloadedStrings #-}

-- | What a change does to a file, line by line, for you to read before it is made.
module Diff (diff, counts, visible, inOrder) where

import Data.Char (GeneralCategory (..), generalCategory, ord)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

data Line = Same Text | Gone Text | New Text

compareLines :: [Text] -> [Text] -> [Line]
compareLines old new = map Same start ++ middle (take (length old' - shared) old') (take (length new' - shared) new')
                       ++ map Same (drop (length old' - shared) old')
  where
    start = map fst (takeWhile (uncurry (==)) (zip old new))
    old' = drop (length start) old
    new' = drop (length start) new
    shared = length (takeWhile (uncurry (==)) (zip (reverse old') (reverse new')))

-- | The longest common subsequence, unless the parts that differ are so large
-- that it is clearer (and far quicker) to show one replacing the other.
middle :: [Text] -> [Text] -> [Line]
middle old new
  | length old * length new > 4000000 = map Gone old ++ map New new
  | otherwise = follow old new table
  where
    -- table !! i !! j: length of the longest common part from line i and line j
    table = foldr row [replicate (length new + 1) (0 :: Int)] old
    row a rows@(below : _) = scanRow a new below : rows
    row _ [] = []
    -- one row from the row below it
    scanRow a (b : bs) (under : down@(diagonal : _)) =
      let rest = scanRow a bs down
          across = case rest of
            (n : _) -> n
            [] -> 0
          best = if a == b then 1 + diagonal else max under across
      in under `seq` best : rest
    scanRow _ _ _ = [0]
    follow (a : as) (b : bs) here@((_ : across : _) : below@((down : diagonal) : _))
      | a == b = Same a : follow as bs (diagonal : map (drop 1) (drop 1 below))
      | down >= across = Gone a : follow as (b : bs) below
      | otherwise = New b : follow (a : as) bs (map (drop 1) here)
    follow as bs _ = map Gone as ++ map New bs

-- | Lines added and removed.
counts :: Text -> Text -> (Int, Int)
counts old new = (length [ () | New _ <- found ], length [ () | Gone _ <- found ])
  where found = compareLines (T.lines old) (T.lines new)

-- | Lines marked - and +, with three unchanged lines around each change.
diff :: Text -> Text -> Text
diff old new = T.unlines (render True marked)
  where
    found = compareLines (T.lines old) (T.lines new)
    changed l = case l of Same _ -> False; _ -> True
    -- how far each line is from the change before it, and after it
    since = drop 1 . scanl (\d l -> if changed l then 0 else d + 1) (100 :: Int)
    before = since found
    after = reverse (since (reverse found))
    marked = [ (min a b <= 3, l) | (l, a, b) <- zip3 found before after ]
    render _ [] = []
    render gap ((False, _) : rest) = [ "  …" | gap ] ++ render False rest
    render _ ((True, l) : rest) = mark l : render True rest
    mark (Same t) = "  " <> t
    mark (Gone t) = "- " <> t
    mark (New t) = "+ " <> t

-- | Characters that could make text look like something it isn't (controls,
-- and the ones that reorder what is drawn) are shown as their numbers.
visible :: Text -> Text
visible = T.concatMap $ \c ->
  if c `elem` ("\n\t" :: String) || generalCategory c `notElem` [Control, Format, LineSeparator, ParagraphSeparator]
    then T.singleton c
    else numbered c

-- | Shows only the characters that reorder what is drawn as their numbers, so
-- a line can't read as something other than it is. Unlike 'visible', it leaves
-- the joiners that emoji and some scripts need, so it suits a reply.
inOrder :: Text -> Text
inOrder = T.concatMap $ \c ->
  if (c >= '\x202A' && c <= '\x202E') || (c >= '\x2066' && c <= '\x2069') then numbered c else T.singleton c

numbered :: Char -> Text
numbered c = T.pack ("\\u{" <> showHex (ord c) "}")
