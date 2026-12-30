{-# LANGUAGE CPP, OverloadedStrings, OverloadedLabels, ScopedTypeVariables, MultiWayIf #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

-- | Dropping a text file onto the message box puts its contents into the
-- message, so you see exactly what will be sent. Only files on this computer
-- are read.
module Attach (acceptFileDrops, titleFrom) where

import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import Data.GI.Base
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified GI.Gdk as Gdk
import qualified GI.GObject as GObject
import qualified GI.Gtk as Gtk
import Network.URI (URI (..), URIAuth (..), parseURI, unEscapeString)
import System.FilePath
import System.IO
#ifdef mingw32_HOST_OS
import System.Directory (doesFileExist)
#else
import System.Posix.Files (getFileStatus, isRegularFile)
#endif

import Widgets (ui)

-- | Dropped files may take a message this far. It is about 30,000 tokens, which
-- leaves a 40k context room for the reply.
maxMessageBytes :: Int
maxMessageBytes = 120 * 1024

maxFiles :: Int
maxFiles = 20

-- | Files dropped on the message box, or anywhere on 'zone' around it, are
-- added to the message. 'say' shows a short message to the user, and 'done'
-- runs after a drop.
acceptFileDrops :: Gtk.TextView -> Gtk.Box -> (Text -> IO ()) -> IO () -> IO ()
acceptFileDrops view zone say done = do
  -- The text box already takes drops; the area around it has to be told to.
  Gtk.widgetDragDestSet zone [Gtk.DestDefaultsMotion] Nothing [Gdk.DragActionCopy]
  #dragDestAddUriTargets zone
  #dragDestAddUriTargets view
  receive view view say done
  receive zone view say done

receive :: Gtk.IsWidget w => w -> Gtk.TextView -> (Text -> IO ()) -> IO () -> IO ()
receive target view say done = do
  widget <- Gtk.toWidget target
  -- Set while we are waiting for the list of files we asked for.
  wanted <- newIORef False

  _ <- on widget #dragDrop $ \context _ _ time -> do
    offered <- Gdk.dragContextListTargets context
    names <- mapM Gdk.atomName offered
    case [ a | (a, "text/uri-list") <- zip offered names ] of
      (uriList : _) -> do
        writeIORef wanted True
        #dragGetData widget context uriList time
        pure True
      [] -> pure False  -- ordinary text: let the text box handle it

  _ <- on widget #dragDataReceived $ \context _ _ selection _ time -> do
    ours <- readIORef wanted
    when ours $ do
      writeIORef wanted False
      -- keep the text box from also inserting the file's address
      GObject.signalStopEmissionByName widget "drag-data-received"
      uris <- Gtk.selectionDataGetUris selection
      take' view say uris
      done
      Gtk.dragFinish context True False time
  pure ()

take' :: Gtk.TextView -> (Text -> IO ()) -> [Text] -> IO ()
take' view say uris = do
  say ""  -- clear what the last drop complained about
  buffer <- #getBuffer view
  let append :: Text -> IO ()
      append piece = do
        (start, end) <- #getBounds buffer
        before <- #getText buffer start end False
        let gap | T.null before = ""
                | "\n\n" `T.isSuffixOf` before = ""
                | "\n" `T.isSuffixOf` before = "\n"
                | otherwise = "\n\n"
        #insert buffer end (gap <> piece) (-1)
        (_, new') <- #getBounds buffer
        #placeCursor buffer new'
        mark <- #getInsert buffer
        -- after the box has grown to fit, show the end of what was added
        ui $ #scrollToMark view mark 0 True 0 1
  case mapM localPath uris of
    -- a link dragged from a browser is just text
    Nothing -> append (T.intercalate "\n" uris)
    Just paths -> do
      refused <- forM (take maxFiles paths) $ \file -> do
        (start, end) <- #getBounds buffer
        used <- B.length . encodeUtf8 <$> #getText buffer start end False
        result <- readText (maxMessageBytes - used) file
        case result of
          Left why -> pure [T.pack (takeFileName file) <> " " <> why]
          Right contents -> append (fenced file contents) >> pure []
      say $ T.intercalate " " $
        [ "Only the first " <> T.pack (show maxFiles) <> " files were read."
        | length paths > maxFiles ]
        ++ summary (concat refused)
  #grabFocus view

-- One line however many files were refused.
summary :: [Text] -> [Text]
summary whys
  | length whys <= 3 = whys
  | otherwise = take 3 whys ++ ["And " <> T.pack (show (length whys - 3)) <> " more weren't added."]

localPath :: Text -> Maybe FilePath
localPath uri = do
  u <- parseURI (T.unpack (T.strip uri))
  guard (uriScheme u == "file:")
  guard (maybe True ((`elem` ["", "localhost"]) . uriRegName) (uriAuthority u))
  onDisk (unEscapeString (uriPath u))

-- | The path part of a file address, as a file name on this system.
onDisk :: String -> Maybe FilePath
#ifdef mingw32_HOST_OS
-- Only paths on a drive letter. A network share would mean a connection.
onDisk ('/' : drive : ':' : rest) | isAsciiLetter drive = Just (drive : ':' : rest)
  where isAsciiLetter c = c `elem` (['a' .. 'z'] ++ ['A' .. 'Z'])
onDisk _ = Nothing
#else
onDisk = Just
#endif

isFile :: FilePath -> IO Bool
#ifdef mingw32_HOST_OS
isFile = doesFileExist
#else
isFile path = isRegularFile <$> getFileStatus path  -- not a pipe or a device
#endif

-- | 'Left' says why the file was refused. 'room' is how many bytes still fit.
readText :: Int -> FilePath -> IO (Either Text Text)
readText room path = handle (\(_ :: IOException) -> pure (Left "couldn't be read.")) $ do
  regular <- isFile path
  if not regular then pure (Left "isn't a file.") else do
    bytes <- withBinaryFile path ReadMode (\h -> B.hGet h (max 0 room + 1))
    pure $ if
      | B.length bytes > room ->
          Left ("doesn't fit: a message can hold "
                <> T.pack (show (maxMessageBytes `div` 1024)) <> " KB.")
      | B.elem 0 bytes -> Left "isn't a text file."
      | otherwise -> either (const (Left "isn't a UTF-8 text file.")) (Right . unmarked) (decodeUtf8' bytes)
  where unmarked t = maybe t id (T.stripPrefix "\xFEFF" t)  -- byte order mark

-- | A chat's title: what you typed, leaving dropped files out. A message that
-- is only files is named after them.
titleFrom :: Text -> Text
titleFrom message = T.take 60 $ T.unwords $ T.words $
  if all (T.null . T.strip) typed then T.intercalate ", " names else T.unlines typed
  where
    (typed, names) = split (T.lines message)
    split (l : open : rest)
      | Just name <- T.stripPrefix "File: " l, "```" `T.isPrefixOf` open =
          let remaining = drop 1 (dropWhile (/= T.takeWhile (== '`') open) rest)
              (t, n) = split remaining
          in (t, name : n)
    split (l : rest) = let (t, n) = split rest in (l : t, n)
    split [] = ([], [])

-- | A Markdown code block that the contents can't break out of.
fenced :: FilePath -> Text -> Text
fenced path contents =
  "File: " <> T.pack (takeFileName path) <> "\n"
  <> fence <> T.pack (drop 1 (takeExtension path)) <> "\n"
  <> contents <> (if "\n" `T.isSuffixOf` contents then "" else "\n")
  <> fence <> "\n"
  where
    longest = maximum (0 : [ T.length g | g <- T.groupBy (\a b -> a == '`' && b == '`') contents, "`" `T.isPrefixOf` g ])
    fence = T.replicate (max 3 (longest + 1)) "`"
