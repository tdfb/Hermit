{-# LANGUAGE OverloadedStrings #-}

-- | A theme's nine colours, and reading them from a JSON file. Only colours are
-- taken from a file, and they are rewritten as #rrggbb, so nothing in one can
-- reach the window's styling as anything but a colour.
module Palette (Palette (..), parseTheme, renderTheme) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (digitToInt, intToDigit, isHexDigit, isSpace)
import Data.Foldable (toList)
import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)

data Palette = Palette
  { side, bg, raised, fg, muted, border, accent, model, notes :: Text }
  deriving (Eq, Show)

fields :: [(Text, Palette -> Text)]
fields = [ ("side", side), ("bg", bg), ("raised", raised), ("fg", fg), ("muted", muted)
         , ("border", border), ("accent", accent), ("model", model), ("notes", notes) ]

-- | The theme as written to Hermit's own folder.
renderTheme :: Text -> Palette -> B.ByteString
renderTheme name p = BL.toStrict $ encode $ object
  [ "name" .= name
  , "colors" .= object [ Key.fromText key .= get p | (key, get) <- fields ] ]

-- | Read a theme file: Hermit's own form, or a VS Code colour theme. @bases@ are
-- the themes a file may build on. Gives the name in the file, if it has one.
parseTheme :: [(Text, Palette)] -> B.ByteString -> Either Text (Maybe Text, Palette)
parseTheme bases bytes = do
  text <- either (const (Left "it isn't UTF-8 text")) Right (decodeUtf8' bytes)
  let plain = relaxed (fromMaybe text (T.stripPrefix "\xFEFF" text))
  top <- case eitherDecodeStrict' (encodeUtf8 plain) of
    Right (Object o) -> Right o
    _ -> Left "it isn't a JSON object"
  colors <- case KM.lookup "colors" top of
    Just (Object o) -> Right o
    _ -> Left "it has no \"colors\" object"
  let name = string =<< KM.lookup "name" top
  palette <- if KM.member "editor.background" colors
               then fromVsCode top colors
               else fromHermit bases top colors
  pure (name, palette)

string :: Value -> Maybe Text
string (String s) = Just s
string _ = Nothing

type Rgb = (Int, Int, Int)

-- | #rgb, #rgba, #rrggbb or #rrggbbaa, with its opacity from 0 to 255.
hex :: Text -> Maybe (Rgb, Int)
hex t = do
  digits <- T.unpack <$> T.stripPrefix "#" (T.strip t)
  if not (all isHexDigit digits) then Nothing else
    case length digits of
      n | n == 3 || n == 4 -> build (map (\d -> 17 * digitToInt d) digits)
        | n == 6 || n == 8 -> build (pairs digits)
      _ -> Nothing
  where
    pairs (a : b : rest) = 16 * digitToInt a + digitToInt b : pairs rest
    pairs _ = []
    build [r, g, b] = Just ((r, g, b), 255)
    build [r, g, b, a] = Just ((r, g, b), a)
    build _ = Nothing

-- | A colour that isn't opaque, as it would look on this background.
over :: Rgb -> (Rgb, Int) -> Rgb
over under (top, a) = blend (fromIntegral a / 255) under top

-- | From the first colour towards the second.
blend :: Double -> Rgb -> Rgb -> Rgb
blend w (r, g, b) (r', g', b') = (step r r', step g g', step b b')
  where step x y = round (fromIntegral x * (1 - w) + fromIntegral y * w :: Double)

showRgb :: Rgb -> Text
showRgb (r, g, b) = T.pack ('#' : concatMap two [r, g, b])
  where two n = [intToDigit (n `div` 16), intToDigit (n `mod` 16)]

dark :: Rgb -> Bool
dark (r, g, b) = 299 * r + 587 * g + 114 * b < 128000

-- | Fill in whatever wasn't given from the background and text colours.
complete :: Rgb -> Rgb -> (Text -> Maybe Rgb) -> Palette
complete back ink given = Palette
  (pick "side" (blend 0.04 back ink)) (showRgb back) (pick "raised" (blend 0.09 back ink))
  (showRgb ink) (pick "muted" (blend 0.62 back ink)) (pick "border" (blend 0.18 back ink))
  (pick "accent" highlight) (pick "model" (fromMaybe highlight (given "accent")))
  (pick "notes" (192, 98, 28))
  where
    pick key other = showRgb (fromMaybe other (given key))
    highlight = if dark back then (122, 162, 247) else (53, 104, 200)

fromHermit :: [(Text, Palette)] -> KM.KeyMap Value -> KM.KeyMap Value -> Either Text Palette
fromHermit bases top colors = do
  base <- case string =<< KM.lookup "base" top of
    Nothing -> Right Nothing
    Just wanted -> case [ p | (n, p) <- bases, T.toLower n == T.toLower wanted ] of
      p : _ -> Right (Just p)
      [] -> Left ("its base must be one of " <> T.intercalate ", " (map fst bases))
  entries <- mapM entry (KM.toList colors)
  let start = maybe [] (\p -> [ (key, c) | (key, get) <- fields, Just (c, _) <- [hex (get p)] ]) base
      back = maybe (lookup "bg" start) (\(c, a) -> Just (over (fromMaybe (0, 0, 0) (lookup "bg" start)) (c, a)))
               (lookup "bg" entries)
  under <- maybe (Left "it needs a \"bg\" colour, or a \"base\" theme") Right back
  let mine = [ (key, over under c) | (key, c) <- entries ]
      given key = lookup key mine <|> lookup key start
  ink <- maybe (Left "it needs an \"fg\" colour, or a \"base\" theme") Right (given "fg")
  pure (complete under ink given)
  where
    entry (k, v)
      | key `notElem` map fst fields =
          Left ("\"" <> T.take 30 key <> "\" isn't one of " <> T.intercalate ", " (map fst fields))
      | otherwise = case hex =<< string v of
          Just c -> Right (key, c)
          Nothing -> Left ("\"" <> key <> "\" isn't a colour like #282a36")
      where key = Key.toText k

fromVsCode :: KM.KeyMap Value -> KM.KeyMap Value -> Either Text Palette
fromVsCode top colors = do
  let raw key = hex =<< string =<< KM.lookup (Key.fromText key) colors
  back <- maybe (Left "its editor.background isn't a colour") (Right . over (0, 0, 0)) (raw "editor.background")
  let first keys = listToMaybe (map (over back) (mapMaybe raw keys))
      ink = fromMaybe (if dark back then (240, 240, 240) else (30, 30, 30))
              (first ["editor.foreground", "foreground"])
      tokens = case KM.lookup "tokenColors" top of
        Just (Array a) -> [ o | Object o <- toList a ]
        _ -> []
      scopes o = case KM.lookup "scope" o of
        Just (String s) -> map T.strip (T.splitOn "," s)
        Just (Array a) -> mapMaybe string (toList a)
        _ -> []
      -- the colour the theme gives one kind of code
      token wanted = listToMaybe
        [ over back c | o <- tokens, wanted `elem` scopes o, Just (Object s) <- [KM.lookup "settings" o]
        , Just c <- [hex =<< string =<< KM.lookup "foreground" s] ]
      given key = case key of
        "side" -> first ["sideBar.background", "activityBar.background"]
        "raised" -> first ["list.hoverBackground", "input.background", "editorWidget.background"]
        "muted" -> first ["descriptionForeground"]
        "border" -> first ["panel.border", "input.border", "input.background", "editorGroup.border"]
        "accent" -> first ["focusBorder", "button.background"]
        "model" -> token "entity.name.function" <|> first ["textLink.foreground"]
        "notes" -> token "variable.parameter" <|> first ["editorWarning.foreground"]
        _ -> Nothing
  pure (complete back ink given)

-- | VS Code's files may have comments and trailing commas, which JSON forbids.
relaxed :: Text -> Text
relaxed = T.pack . commas . comments . T.unpack
  where
    comments ('"' : rest) = '"' : inString comments rest
    comments ('/' : '/' : rest) = comments (dropWhile (/= '\n') rest)
    comments ('/' : '*' : rest) = ' ' : comments (afterBlock rest)
    comments (c : rest) = c : comments rest
    comments [] = []
    commas ('"' : rest) = '"' : inString commas rest
    commas (',' : rest)
      | (c : _) <- dropWhile isSpace rest, c == '}' || c == ']' = commas rest
    commas (c : rest) = c : commas rest
    commas [] = []
    inString next ('\\' : c : rest) = '\\' : c : inString next rest
    inString next ('"' : rest) = '"' : next rest
    inString next (c : rest) = c : inString next rest
    inString _ [] = []
    afterBlock ('*' : '/' : rest) = rest
    afterBlock (_ : rest) = afterBlock rest
    afterBlock [] = []
