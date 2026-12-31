{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}

-- | Saving one chat as a Markdown file, which is not encrypted.
module Export (exportChat, toMarkdown) where

import CMarkGFM
import Control.Exception
import Control.Monad
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified GI.Gtk as Gtk
import System.Directory
import System.FilePath
import System.IO

import Store

-- | A Markdown viewer would load images and HTML from the internet, so a
-- message containing either is written as source in a code block instead.
safe :: Text -> Text
safe t
  | loads (commonmarkToNode [] [extTable, extStrikethrough, extAutolink] t) =
      fence <> "markdown\n" <> t <> "\n" <> fence
  | otherwise = t
  where
    loads (Node _ kind kids) = case kind of
      IMAGE _ _ -> True
      HTML_BLOCK _ -> True
      HTML_INLINE _ -> True
      _ -> any loads kids
    longest = maximum (0 : [ T.length g | g <- T.groupBy (\a b -> a == '`' && b == '`') t, "`" `T.isPrefixOf` g ])
    fence = T.replicate (max 3 (longest + 1)) "`"

-- Titles and model names go on heading lines.
plain :: Text -> Text
plain = T.filter (`notElem` ("<>![]\n\r" :: String))

toMarkdown :: (Text -> Text) -> Chat -> Text
toMarkdown title c = T.intercalate "\n\n" (("# " <> plain (chatTitle c)) : map entry (chatLog c)) <> "\n"
  where
    entry (User t _) = "## You\n\n" <> safe t
    entry (Reply m _ t) = "## " <> plain (title m) <> "\n\n" <> safe t
    entry (Note t) = T.intercalate "\n" (map ("> " <>) (T.lines (safe t)))

fileName :: Text -> FilePath
fileName title = case T.unpack (T.strip (T.map tidy title)) of
  "" -> "chat.md"
  name -> take 80 (dropWhile (== '.') name) <.> "md"
  where tidy ch = if ch `elem` ("/\\:*?\"<>|" :: String) || ch < ' ' then ' ' else ch

-- | Ask where to save, then write a file only you can read. 'say' shows the outcome.
exportChat :: Gtk.Window -> (Text -> IO ()) -> (Text -> Text) -> Chat -> IO ()
exportChat parent say title c = do
  dialog <- Gtk.fileChooserNativeNew (Just "Export chat (the file is not encrypted)")
    (Just parent) Gtk.FileChooserActionSave (Just "Export") (Just "Cancel")
  Gtk.fileChooserSetCurrentName dialog (T.pack (fileName (chatTitle c)))
  Gtk.fileChooserSetDoOverwriteConfirmation dialog True
  answer <- Gtk.nativeDialogRun dialog
  when (answer == fromIntegral (fromEnum Gtk.ResponseTypeAccept)) $
    Gtk.fileChooserGetFilename dialog >>= mapM_ (\path ->
      (write path >> say ("Exported to " <> T.pack path <> " (not encrypted)."))
        `catch` \e -> say ("Couldn't export: " <> T.pack (displayException (e :: IOException))))
  Gtk.nativeDialogDestroy dialog
  where
    -- Temporary files are created readable by their owner only.
    write path = do
      (tmp, h) <- openTempFile (takeDirectory path) ".hermit-export.md"
      (hSetEncoding h utf8 >> TIO.hPutStr h (toMarkdown title c) >> hClose h >> renameFile tmp path)
        `onException` (hClose h >> removeFile tmp)
