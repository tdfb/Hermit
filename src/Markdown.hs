{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

-- | Turns a reply's Markdown into widgets. All model text is escaped, links are
-- shown as plain text and images are never loaded, so nothing here can open a
-- connection.
module Markdown (renderMarkdown, Piece (..), pieces, quotation, codeBlock) where

import CMarkGFM
import Control.Monad
import Data.GI.Base
import Data.Int (Int32)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified GI.Gtk as Gtk

import Diff (inOrder)
import Widgets

data Place = Place { depth :: Int32, quoted :: Bool }

data Block
  = Prose Place Text            -- ^ Pango markup
  | Code Place Text Text        -- ^ language, source
  | Table Place [[Text]]        -- ^ rows of markup; the first is the header
  | Divider Place

parse :: Text -> [Block]
parse = block (Place 0 False) . commonmarkToNode [] [extTable, extStrikethrough, extAutolink]

block :: Place -> Node -> [Block]
block place node@(Node _ kind kids) = case kind of
  DOCUMENT -> concatMap (block place) kids
  PARAGRAPH -> [Prose place (inlines kids)]
  HEADING level ->
    let size = case level of 1 -> "x-large"; 2 -> "large"; _ -> "medium"
    in [Prose place ("<span size=\"" <> size <> "\" weight=\"bold\">" <> inlines kids <> "</span>")]
  BLOCK_QUOTE -> concatMap (block place { quoted = True }) kids
  CODE_BLOCK info source -> [Code place (T.takeWhile (/= ' ') info) (T.dropWhileEnd (== '\n') source)]
  LIST attrs -> concat (zipWith (item place attrs) [listStart attrs ..] kids)
  THEMATIC_BREAK -> [Divider place]
  HTML_BLOCK raw -> [Prose place (escape (T.strip raw))]
  TABLE _ -> [Table place [ [ inlines cell | Node _ _ cell <- cells ] | Node _ _ cells <- kids ]]
  _ -> [Prose place (inline node)]

-- A list item: its marker goes in front of its first paragraph.
item :: Place -> ListAttributes -> Int -> Node -> [Block]
item place attrs number (Node _ _ kids) =
  case concatMap (block inner) kids of
    Prose p first : rest -> Prose p (marker <> first) : rest
    rest -> Prose inner marker : rest
  where
    inner = place { depth = depth place + 1 }
    marker = case listType attrs of
      BULLET_LIST -> "•  "
      ORDERED_LIST -> T.pack (show number) <> ".  "

inlines :: [Node] -> Text
inlines = T.concat . map inline

inline :: Node -> Text
inline (Node _ kind kids) = case kind of
  TEXT t -> escape t
  SOFTBREAK -> "\n"
  LINEBREAK -> "\n"
  CODE t -> tag "tt" (escape t)
  EMPH -> tag "i" (inlines kids)
  STRONG -> tag "b" (inlines kids)
  STRIKETHROUGH -> tag "s" (inlines kids)
  LINK url _ -> let shown = inlines kids
                in if shown == escape url then shown else shown <> " (" <> escape url <> ")"
  IMAGE url _ -> "[image: " <> inlines kids <> " " <> escape url <> "]"
  HTML_INLINE t -> escape t
  _ -> inlines kids
  where tag name body = "<" <> name <> ">" <> body <> "</" <> name <> ">"

escape :: Text -> Text
escape = T.concatMap one . inOrder . T.filter (\c -> c >= ' ' || c == '\n' || c == '\t')
  where one '&' = "&amp;"
        one '<' = "&lt;"
        one '>' = "&gt;"
        one '"' = "&quot;"
        one '\'' = "&#39;"
        one c = T.singleton c

-- | A part of your own message.
data Piece
  = Plain Text
  | Quote Text         -- ^ without its @>@ marks
  | Fenced Text Text   -- ^ language, contents

-- | Splits your own message at its ``` code blocks and @>@ quotations.
-- Everything else stays just as typed. A block that is never closed runs to the
-- end.
pieces :: Text -> [Piece]
pieces = prose [] . T.lines
  where
    prose seen [] = flush seen
    prose seen (l : rest) = case opening l of
      Just (mark, language) ->
        let (inside, remaining) = break (closes mark) rest
        in flush seen ++ Fenced language (T.intercalate "\n" inside) : prose [] (drop 1 remaining)
      Nothing
        | Just _ <- quoted' l ->
            let (quote, remaining) = span (isJust . quoted') (l : rest)
            in flush seen ++ Quote (T.intercalate "\n" (mapMaybe quoted' quote)) : prose [] remaining
        | otherwise -> prose (l : seen) rest
    -- "> text", or ">" for an empty line; not the ">>>" of a Python session
    quoted' l = if l == ">" then Just "" else T.stripPrefix "> " l
    flush seen =
      let body = T.dropAround (== '\n') (T.intercalate "\n" (reverse seen))
      in [ Plain body | not (T.null body) ]
    opening l =
      let t = T.stripStart l
          c = T.take 1 t
          mark = T.takeWhile (\ch -> T.singleton ch == c) t
          info = T.strip (T.drop (T.length mark) t)
          -- only after ``` would a ` make it inline code instead
          plain = c == "~" || not ("`" `T.isInfixOf` info)
      in if c `elem` ["`", "~"] && T.length mark >= 3 && plain
           then Just (mark, T.takeWhile (/= ' ') info) else Nothing
    closes mark l =
      let t = T.strip l
      in mark `T.isPrefixOf` t && T.all (== T.head mark) t

-- | Selected text as it goes into your message: marked with @>@, or between
-- fences if it is code, so its layout is kept.
quotation :: Bool -> Text -> Text
quotation False = T.intercalate "\n" . map (\l -> if T.null l then ">" else "> " <> l) . T.lines
quotation True = \code ->
  let starts = map T.stripStart (T.lines code)
      -- longer than any run of ~ in the code, so that none of them closes it
      tildes = maximum (4 : map ((+ 1) . T.length . T.takeWhile (== '~')) starts)
      mark = if any (T.isPrefixOf "```") starts then T.replicate tildes "~" else "```"
  in T.intercalate "\n" [mark, code, mark]

---------------------------------------------------------------- widgets

renderMarkdown :: Text -> IO [Gtk.Widget]
renderMarkdown = mapM widget . parse . T.filter (/= '\0')

markupLabel :: Text -> IO Gtk.Label
markupLabel markup = do
  l <- label ""
  #setMarkup l markup
  set l [#selectable := True]
  pure l

placed :: Gtk.IsWidget w => Place -> w -> IO Gtk.Widget
placed place w = do
  Gtk.widgetSetMarginStart w (22 * depth place)
  when (quoted place) $ styled "quote" w
  Gtk.toWidget w

-- Long lines scroll sideways inside their own box.
sideways :: Gtk.IsWidget w => w -> IO Gtk.ScrolledWindow
sideways child = do
  s <- new Gtk.ScrolledWindow
    [#vscrollbarPolicy := Gtk.PolicyTypeNever, #propagateNaturalHeight := True]
  #add s child
  pure s

widget :: Block -> IO Gtk.Widget
widget (Prose place markup) = markupLabel markup >>= placed place
widget (Divider place) = do
  -- in a box, as a separator doesn't draw the quotation's line beside it
  box <- new Gtk.Box [#orientation := Gtk.OrientationVertical]
  new Gtk.Separator [#orientation := Gtk.OrientationHorizontal] >>= #add box
  placed place box
widget (Code place language source) = codeBlock language source >>= placed place
widget (Table place rows) = do
  grid <- new Gtk.Grid [#columnSpacing := 20, #rowSpacing := 6]
  styled "table" grid
  forM_ (zip [0 ..] rows) $ \(y, cells) ->
    forM_ (zip [0 ..] cells) $ \(x, markup) -> do
      cell <- markupLabel (if y == 0 then "<b>" <> markup <> "</b>" else markup)
      set cell [#maxWidthChars := 40, #valign := Gtk.AlignStart]
      #attach grid cell x y 1 1
  set grid [#halign := Gtk.AlignStart]
  placed place grid  -- cells wrap, so no scrolling box is needed

-- | Code under its language and a copy button. Long lines scroll sideways. The
-- button copies the code as it is, whatever had to be shown by number.
codeBlock :: Text -> Text -> IO Gtk.Widget
codeBlock language source = do
  box <- new Gtk.Box [#orientation := Gtk.OrientationVertical]
  styled "code" box
  header <- new Gtk.Box [#orientation := Gtk.OrientationHorizontal]
  name <- new Gtk.Label [#label := if T.null language then "code" else inOrder language, #xalign := 0]
  styled "codelang" name
  copy <- copyButton (pure source)
  #packStart header name True True 0
  #packStart header copy False False 0
  body <- new Gtk.Label [#label := inOrder source, #selectable := True, #xalign := 0, #yalign := 0]
  styled "codetext" body
  scroll <- sideways body
  #packStart box header False False 0
  #packStart box scroll False False 0
  Gtk.toWidget box
