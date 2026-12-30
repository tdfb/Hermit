{-# LANGUAGE CPP, OverloadedStrings, ScopedTypeVariables, MultiWayIf #-}

-- | The folder attached to a chat. The model can list it and read text files in
-- it: nothing is written, hidden files are skipped, links are not followed and
-- nothing outside the folder can be reached. No network code is here.
module Folder
  ( checkFolder, listFolder, readPart, partBytes, isFile, forgetFolder, folderTools
  ) where

import Control.Exception
import Control.Monad
import Data.Maybe (fromMaybe)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as B
#ifdef mingw32_HOST_OS
import Data.Char (toUpper)
#endif
import Data.List (isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import System.Directory
import System.FilePath
import System.IO
#ifndef mingw32_HOST_OS
import System.Posix.Files (getFileStatus, isRegularFile)
#endif

maxListed, partBytes, maxFileBytes :: Int
maxListed = 500                  -- entries in one listing
partBytes = 40 * 1024            -- text returned by one read
maxFileBytes = 4 * 1024 * 1024   -- larger files are refused

-- | Not listed unless asked for by name: large and rarely what you mean.
bulky :: [FilePath]
bulky = ["node_modules", "__pycache__", "dist-newstyle", "target", "venv"]

isFile :: FilePath -> IO Bool
#ifdef mingw32_HOST_OS
isFile = doesFileExist
#else
isFile path = isRegularFile <$> getFileStatus path  -- not a pipe or a device
#endif

-- | Whether a folder may be attached. Returns its real path. Your whole home
-- folder, a drive or a network share is too much to hand over.
checkFolder :: FilePath -> IO (Either Text FilePath)
checkFolder chosen = handle (\(_ :: IOException) -> pure (Left "That folder couldn't be opened.")) $ do
  real <- canonicalizePath chosen
  home <- getHomeDirectory >>= canonicalizePath
  exists <- doesDirectoryExist real
  let parts = splitDirectories real
  pure $ if
    | not exists -> Left "That isn't a folder."
    | "\\\\" `isPrefixOf` real -> Left "A network folder can't be attached."
    | length parts < 2 || parts `isPrefixOf` splitDirectories home ->
        Left "Choose a project folder, not your whole home folder or a drive."
    | otherwise -> Right real

-- | Turn a path the model gave into one inside the folder, or say why not.
resolve :: FilePath -> Text -> IO (Either Text FilePath)
resolve root given = handle (\(_ :: IOException) -> pure (Left "There is no such file or folder.")) $ do
  let wanted = T.unpack (T.strip given)
      parts = filter (`notElem` ["", "."]) (splitDirectories wanted)
  if isAbsolute wanted || hasDrive wanted || any odd' parts
    then pure (Left "Use a path inside the folder, relative to it. Hidden files can't be read.")
    else do
      top <- canonicalizePath root
      walk top top parts
  where
    hidden = ("." `isPrefixOf`)
    odd' part = hidden part
#ifdef mingw32_HOST_OS
      -- drive letters and streams, and names Windows treats as devices
      || ':' `elem` part || device (map toUpper (takeWhile (/= '.') part))
    device name = name `elem` ["CON", "PRN", "AUX", "NUL"]
      || (take 3 name `elem` ["COM", "LPT"] && length name == 4)
#endif
    walk top here [] = do
      real <- canonicalizePath here
      let above = splitDirectories top
          under = drop (length above) (splitDirectories real)
      -- checked again on the real path, in case a name was spelled another way
      pure $ if above `isPrefixOf` splitDirectories real && not (any hidden under)
               then Right here else Left "That is outside the folder, or hidden."
    walk top here (part : rest) = do
      let next = here </> part
      link <- pathIsSymbolicLink next
      if link then pure (Left "That is a link, and links aren't followed.")
              else walk top next rest

-- | Files and folders below 'under', nearest first.
listFolder :: FilePath -> Text -> IO (Either Text Text)
listFolder root under = resolve root under >>= \found -> case found of
  Left why -> pure (Left why)
  Right start -> do
    there <- doesDirectoryExist start
    if not there then pure (Left "That isn't a folder.") else do
      (entries, more) <- walk start [""] maxListed
      pure $ Right $ T.unlines $
        (if null entries then ["(nothing to list)"] else entries)
        ++ [ "(There is more. List a subfolder to see it.)" | more ]
  where
    -- breadth first, so the top of the folder is never crowded out
    walk _ [] _ = pure ([], False)
    walk start (dir : queue) left = do
      names <- handle (\(_ :: IOException) -> pure []) $
        sort . filter (not . ("." `isPrefixOf`)) <$> listDirectory (start </> dir)
      found <- forM (take left names) $ \name -> handle (\(_ :: IOException) -> pure Nothing) $ do
        let path = dir </> name
            full = start </> path
        link <- pathIsSymbolicLink full
        folder <- doesDirectoryExist full
        if link then pure Nothing
        else if folder then
          pure (Just (T.pack path <> "/", [ path | name `notElem` bulky ]))
        else do
          size <- getFileSize full
          pure (Just (T.pack path <> "  (" <> T.pack (show ((size + 1023) `div` 1024)) <> " KB)", []))
      let here = [ line | Just (line, _) <- found ]
          below = concat [ sub | Just (_, sub) <- found ]
          remaining = left - length here
      if length names > left || (remaining <= 0 && not (null (queue ++ below)))
        then pure (here, True)
        else do
          (rest, more) <- walk start (queue ++ below) remaining
          pure (here ++ rest, more)

-- | Text of a file from a line on, up to 'partBytes'.
readPart :: FilePath -> Text -> Int -> IO (Either Text Text)
readPart root name from = resolve root name >>= \found -> case found of
  Left why -> pure (Left why)
  Right path -> handle (\(_ :: IOException) -> pure (Left "That file couldn't be read.")) $ do
    regular <- isFile path
    if not regular then pure (Left "That isn't a file.") else do
      bytes <- withBinaryFile path ReadMode (\h -> B.hGet h (maxFileBytes + 1))
      pure $ if
        | B.length bytes > maxFileBytes -> Left "That file is too large to read."
        | B.elem 0 bytes -> Left "That isn't a text file."
        | otherwise -> either (const (Left "That isn't a UTF-8 text file.")) (Right . part) (decodeUtf8' bytes)
  where
    part text =
      -- files written on Windows end their lines with CR LF
      let ls = map (\l -> fromMaybe l (T.stripSuffix "\r" l))
                 (T.lines (fromMaybe text (T.stripPrefix "\xFEFF" text)))
          first = max 1 from
          rest = drop (first - 1) ls
          sizes = scanl1 (+) (map ((+ 1) . B.length . encodeUtf8) rest)
          fit = length (takeWhile (<= partBytes) sizes)
          shown = if fit == 0 then map (T.take (partBytes `div` 4)) (take 1 rest) else take fit rest
          next = first + length shown
      in T.unlines shown <>
           if next <= length ls
             then "[Lines " <> number first <> " to " <> number (next - 1) <> " of " <> number (length ls)
                  <> ". For more, read again with start_line " <> number next <> ".]"
             else ""
    number = T.pack . show

folderTools :: [Value]
folderTools =
  [ tool "list_files" "List the files in the attached folder."
      [ ("path", "string", "A subfolder; leave out for the whole folder") ] []
  , tool "read_file" "Read a text file in the attached folder."
      [ ("path", "string", "Path relative to the folder")
      , ("start_line", "integer", "First line to read; leave out to start at the top") ] ["path"]
  ]
  where
    tool :: Text -> Text -> [(Key, Text, Text)] -> [Text] -> Value
    tool name about fields required = object
      [ "type" .= ("function" :: Text)
      , "function" .= object
          [ "name" .= name, "description" .= about
          , "parameters" .= object
              [ "type" .= ("object" :: Text)
              , "properties" .= object
                  [ key .= object ["type" .= kind, "description" .= what] | (key, kind, what) <- fields ]
              , "required" .= required ] ] ]

-- | The history with everything that came from a folder taken out, for when you
-- detach it. The messages stay in place; their contents go.
forgetFolder :: [Value] -> [Value]
forgetFolder = go []
  where
    -- 'ids' are the folder calls made by the assistant message just passed
    go _ [] = []
    go ids (m@(Object o) : rest)
      | field "role" == Just (String "assistant")
      , Just (Array calls) <- field "tool_calls" =
          let ours = [ i | c <- foldr (:) [] calls, isFolderCall c, Just i <- [part "id" c] ]
              emptied c
                | isFolderCall c = set "function" (maybe Null (set "arguments" (String "{}")) (part "function" c)) c
                | otherwise = c
          in set "tool_calls" (Array (fmap emptied calls)) m : go ours rest
      | field "role" == Just (String "tool"), Just i <- field "tool_call_id", i `elem` ids =
          set "content" (String "(removed: the user detached the folder)") m : go ids rest
      | otherwise = m : go (if field "role" == Just (String "tool") then ids else []) rest
      where field key = parseMaybe (.: key) o :: Maybe Value
    go _ (m : rest) = m : go [] rest
    part :: Key -> Value -> Maybe Value
    part key = parseMaybe (withObject "object" (.: key))
    isFolderCall c = (part "function" c >>= part "name")
      `elem` [Just (String "list_files"), Just (String "read_file")]
    set key value (Object o) = Object (KM.insert key value o)
    set _ _ other = other
