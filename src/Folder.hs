{-# LANGUAGE LambdaCase, CPP, OverloadedStrings, ScopedTypeVariables, MultiWayIf #-}

-- | The folders attached to a chat, and Hermit's own tools for them. The model
-- can list, search and read them, and change files in the ones marked "read and
-- write". Hidden files are skipped, links are not followed and nothing outside
-- the folders can be reached. No network code is here.
module Folder
  ( Attached (..), labels, checkFolder, checkWritable, stillAllowed
  , listFolder, readPart, readPartUpTo, globSearch, grepSearch
  , Change (..), Plan (..), planChange, applyPlan
  , partBytes, isFile, forgetFolder
  ) where

import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as B
#ifdef mingw32_HOST_OS
import Data.Char (toLower, toUpper)
#endif
import Data.List (find, intercalate, isPrefixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import System.Directory hiding (Permissions (..))
import System.FilePath
import System.IO
#ifndef mingw32_HOST_OS
import System.Posix.Files (getFileStatus, isRegularFile)
#endif
import Text.Regex.TDFA
  ( CompOption (multiline), Regex, defaultCompOpt, defaultExecOpt, makeRegexOptsM, matchTest )
import Text.Regex.TDFA.Text ()

maxListed, maxFound, maxSearched, partBytes, maxFileBytes, maxChangeBytes :: Int
maxListed = 500                  -- entries in one listing
maxFound = 100                   -- matches from one search
maxSearched = 5000               -- files looked at by one search
partBytes = 40 * 1024            -- text returned by one read
maxFileBytes = 4 * 1024 * 1024   -- larger files are refused
maxChangeBytes = 1024 * 1024     -- the largest file it may write

-- | Left out of a listing or search from above, but not if the path names it.
bulky :: [FilePath]
bulky = ["node_modules", "__pycache__", "dist-newstyle", "target", "venv"]

data Attached = Attached { attachedPath :: FilePath, writable :: Bool }
  deriving (Eq, Show)

-- | The name each folder goes by in tool calls: its own, numbered if shared.
labels :: [Attached] -> [(FilePath, Attached)]
labels = go []
  where
    go _ [] = []
    go taken (a : rest) =
      let base = takeFileName (dropTrailingPathSeparator (attachedPath a))
          name = fromMaybe base (find (`notElem` taken) (base : [ base <> "-" <> show i | i <- [2 :: Int ..] ]))
      in (name, a) : go (name : taken) rest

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
    | system parts -> Left "That is a system folder. Choose a project folder."
    | otherwise -> Right real

-- | Folders holding the sockets of running programs (the desktop, your SSH
-- agent), which a command could talk its way out of the sandbox through.
system :: [FilePath] -> Bool
#ifdef mingw32_HOST_OS
system _ = False
#else
system parts = case drop 1 parts of
  ["tmp"] -> True
  ["var"] -> True
  ["var", "tmp"] -> True
  ["var", "run"] -> True
  ["usr"] -> True
  ["etc"] -> True
  ("run" : "media" : _ : _ : _) -> False  -- drives you plugged in
  (top : _) -> top `elem` ["run", "proc", "sys", "dev"]
  [] -> True
#endif

-- | Whether an attached folder is still the one you chose, and not, say, since
-- replaced by a link to somewhere else.
stillAllowed :: Attached -> IO Bool
stillAllowed a = do
  now <- checkFolder (attachedPath a)
  pure (now == Right (attachedPath a) && (not (writable a) || checkWritable (attachedPath a) == Right ()))

-- | Whether a folder may be written to. Hidden folders hold settings and
-- startup scripts, Hermit's own among them.
checkWritable :: FilePath -> Either Text ()
checkWritable path
#ifdef mingw32_HOST_OS
  -- the same on Windows, where it is called AppData (temporary files aside)
  | (_ : below) <- dropWhile (/= "appdata") folded, take 2 below /= ["local", "temp"] =
      Left "A folder inside AppData can only be attached read-only."
#endif
  | any hidden (splitDirectories path) =
      Left "A hidden folder, or one inside a hidden folder, can only be attached read-only."
  | otherwise = Right ()
#ifdef mingw32_HOST_OS
  where folded = map (map toLower . filter (/= pathSeparator)) (splitDirectories path)
#endif

hidden :: FilePath -> Bool
hidden = ("." `isPrefixOf`)

-- | Which folder a path is in, and its parts below that folder. A path starts
-- with the folder's name; with only one folder the name may be left out.
{- HLINT ignore locate "Eta reduce" -}  -- odd' does more on Windows
locate :: [Attached] -> Text -> Either Text (FilePath, Attached, [FilePath])
locate folders given
  | isAbsolute wanted || hasDrive wanted || any odd' parts =
      Left "Use a path that starts with an attached folder's name. Hidden files can't be used."
  | otherwise = case (parts, named) of
      (first : rest, _) | Just a <- lookup first named -> Right (first, a, rest)
      (_, [(name, a)]) -> Right (name, a, parts)
      _ -> Left ("Start the path with a folder's name: " <> T.pack (intercalate ", " (map fst named)) <> ".")
  where
    wanted = T.unpack (T.strip given)
    parts = map (filter (/= pathSeparator)) (filter (`notElem` ["", "."]) (splitDirectories wanted))
    named = labels folders
    odd' part = hidden part
#ifdef mingw32_HOST_OS
      -- drive letters and streams, and names Windows treats as devices
      || ':' `elem` part || device (map toUpper (takeWhile (/= '.') part))
    device name = name `elem` ["CON", "PRN", "AUX", "NUL"]
      || (take 3 name `elem` ["COM", "LPT"] && length name == 4)
#endif

inside :: FilePath -> FilePath -> IO Bool
inside top here = do
  real <- canonicalizePath here
  let above = splitDirectories top
      under = drop (length above) (splitDirectories real)
  -- checked on the real path, in case a name was spelled another way
  pure (above `isPrefixOf` splitDirectories real && not (any hidden under))

-- | The real file or folder a model's path means, which must exist.
resolve :: [Attached] -> Text -> IO (Either Text FilePath)
resolve folders given = case locate folders given of
  Left why -> pure (Left why)
  Right (_, a, parts) -> handle (\(_ :: IOException) -> pure (Left "There is no such file or folder.")) $ do
    top <- canonicalizePath (attachedPath a)
    let down here [] = do
          ok <- inside top here
          pure (if ok then Right here else Left "That is outside the folder, or hidden.")
        down here (part : rest) = do
          let next = here </> part
          link <- pathIsSymbolicLink next
          if link then pure (Left "That is a link, and links aren't followed.") else down next rest
    down top parts

-- | Files and folders below 'under', nearest first.
listFolder :: [Attached] -> Text -> IO (Either Text Text)
listFolder folders under
  | T.null (T.strip under) || T.strip under == ".", length folders > 1 =
      pure (Right (T.unlines [ T.pack name <> "/" | (name, _) <- labels folders ]))
  | otherwise = resolve folders under >>= \case
      Left why -> pure (Left why)
      Right start -> do
        there <- doesDirectoryExist start
        if not there then pure (Left "That isn't a folder.") else do
          (entries, more) <- walk start maxListed
          shown <- forM entries $ \(path, folder) ->
            if folder then pure (T.pack path <> "/") else do
              size <- handle (\(_ :: IOException) -> pure 0) (getFileSize (start </> path))
              pure (T.pack path <> "  (" <> T.pack (show ((size + 1023) `div` 1024)) <> " KB)")
          pure $ Right $ T.unlines $
            (if null shown then ["(nothing to list)"] else shown)
            ++ [ "(There is more. List a subfolder to see it.)" | more ]

-- | Paths below a folder, breadth first, so the top is never crowded out. No
-- hidden names or links.
walk :: FilePath -> Int -> IO ([(FilePath, Bool)], Bool)
walk start = go [""]
  where
    go [] _ = pure ([], False)
    go (dir : queue) left = do
      seen <- handle (\(_ :: IOException) -> pure []) $
        sort . filter (not . hidden) <$> listDirectory (start </> dir)
      -- links are left out before counting, so that they take up no room
      names <- filterM (\name -> handle (\(_ :: IOException) -> pure False) $
                          not <$> pathIsSymbolicLink (start </> dir </> name)) seen
      found <- forM (take left names) $ \name -> handle (\(_ :: IOException) -> pure Nothing) $ do
        let path = dir </> name
            full = start </> path
        folder <- doesDirectoryExist full
        pure (Just ((path, folder), [ path | folder, name `notElem` bulky ]))
      let here = [ entry | Just (entry, _) <- found ]
          below = concat [ sub | Just (_, sub) <- found ]
          remaining = left - length here
      if length names > left || (remaining <= 0 && not (null (queue ++ below)))
        then pure (here, True)
        else do
          (rest, more) <- go (queue ++ below) remaining
          pure (here ++ rest, more)

-- | Every file in every attached folder, as (name in tool calls, real path).
allFiles :: [Attached] -> IO ([(Text, FilePath)], Bool)
allFiles folders = do
  found <- forM (labels folders) $ \(name, a) -> do
    (entries, more) <- walk (attachedPath a) maxSearched
    pure ([ (T.pack (slashes (name </> path)), attachedPath a </> path) | (path, False) <- entries ], more)
  let files = concatMap fst found
  pure (take maxSearched files, any snd found || length files > maxSearched)

slashes :: FilePath -> FilePath
slashes = map (\c -> if c == pathSeparator then '/' else c)

-- | The files a search of 'under' covers: all of them if it is empty. The path
-- is read as every other tool reads it.
filesUnder :: [Attached] -> Text -> IO (Either Text ([(Text, FilePath)], Bool))
filesUnder folders under
  | T.strip under `elem` ["", "."] = Right <$> allFiles folders
  | otherwise = case locate folders under of
      Left why -> pure (Left why)
      Right (name, _, parts) -> resolve folders under >>= \case
        Left why -> pure (Left why)
        Right start -> do
          let shown = T.pack (intercalate "/" (name : parts))
          isFolder <- doesDirectoryExist start
          if not isFolder then pure (Right ([(shown, start)], False)) else do
            (entries, more) <- walk start maxSearched
            pure (Right ([ (shown <> "/" <> T.pack (slashes path), start </> path) | (path, False) <- entries ], more))

-- | Files whose path matches a pattern: * and ? within a name, ** across
-- folders, {a,b} for either. A pattern without "/" matches names anywhere.
globSearch :: [Attached] -> Text -> IO (Either Text Text)
globSearch folders sought
  | T.null (T.strip sought) = pure (Left "The call needs a 'pattern' argument.")
  -- each star multiplies the work of matching
  | T.length sought > 200 || T.count "*" sought > 8 = pure (Left "That pattern is too long.")
  | otherwise = do
      (files, more) <- allFiles folders
      let wanted = T.unpack (T.strip sought)
          options = expand wanted
          matches name =
            let parts = splitOn '/' (T.unpack name)
                fits p
                  | '/' `notElem` p = glob p (last parts)
                  -- with or without the folder's name in front
                  | otherwise = glob p (T.unpack name) || glob p (intercalate "/" (drop 1 parts))
            in any fits options
          found = [ name | (name, _) <- files, matches name ]
      pure $ Right $ T.unlines $
        (if null found then ["(no files match)"] else take maxFound found)
        ++ [ "(There are more. Use a narrower pattern.)" | length found > maxFound || more ]
  where
    expand p = case break (== '{') p of
      (before, '{' : rest) | (choices, '}' : after) <- break (== '}') rest ->
        take 32 (concat [ expand (before ++ c ++ after) | c <- splitOn ',' choices ])
      _ -> [p]
    splitOn c s = case break (== c) s of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]

glob :: String -> String -> Bool
glob ('*' : '*' : '/' : p) s = glob p s || case break (== '/') s of
  (_, _ : rest) -> glob ('*' : '*' : '/' : p) rest
  _ -> False
glob ('*' : '*' : p) s = glob p s || maybe False (\(_, rest) -> glob ('*' : '*' : p) rest) (uncons' s)
glob ('*' : p) s = glob p s || case s of
  (c : rest) | c /= '/' -> glob ('*' : p) rest
  _ -> False
glob ('?' : p) (c : s) = c /= '/' && glob p s
glob (a : p) (c : s) = a == c && glob p s
glob p s = null p && null s

uncons' :: [a] -> Maybe (a, [a])
uncons' [] = Nothing
uncons' (x : xs) = Just (x, xs)

-- | Lines matching a regular expression, in text files under 'under' (or all).
grepSearch :: [Attached] -> Text -> Text -> IO (Either Text Text)
grepSearch folders sought under
  | T.null sought = pure (Left "The call needs a 'pattern' argument.")
  -- counted repetition inside counted repetition can use up all the memory
  | T.length sought > 300 || T.count "{" sought > 1 = pure (Left "That pattern is too long or complex.")
  | otherwise = case makeRegexOptsM defaultCompOpt { multiline = True } defaultExecOpt (T.unpack sought) of
      Nothing -> pure (Left "That isn't a regular expression Hermit can use (POSIX extended).")
      Just regex -> filesUnder folders under >>= \case
       Left why -> pure (Left why)
       Right (wanted, more) -> do
        let search found large [] = pure (reverse found, reverse large)
            search found large ((name, path) : rest)
              | length found > maxFound = pure (reverse found, reverse large)
              | otherwise = do
                  text <- textOf (1024 * 1024) path
                  let hits = [ name <> ":" <> T.pack (show n) <> ": " <> T.take 200 (T.strip line)
                             | Right t <- [text], (n, line) <- zip [1 :: Int ..] (T.lines t)
                             , matchTest (regex :: Regex) line ]
                  search (reverse (take (maxFound + 1 - length found) hits) ++ found)
                    ([ name | text == Left tooLarge ] ++ large) rest
        (found, large) <- search [] [] wanted
        pure $ Right $ T.unlines $
          (if null found then ["(nothing matches)"] else take maxFound found)
          ++ [ "(There are more. Use a narrower pattern or path.)" | length found > maxFound || more ]
          -- said, as "nothing matches" would otherwise cover files never read
          ++ [ "(Not searched, being over 1 MB: " <> T.intercalate ", " (take 3 large)
                 <> (if length large > 3 then ", and others" else "") <> ")" | not (null large) ]

tooLarge :: Text
tooLarge = "That file is too large."

-- | A whole text file, or why not.
textOf :: Int -> FilePath -> IO (Either Text Text)
textOf limit path = handle (\(_ :: IOException) -> pure (Left "That file couldn't be read.")) $ do
  regular <- isFile path
  if not regular then pure (Left "That isn't a file.") else do
    bytes <- withBinaryFile path ReadMode (\h -> B.hGet h (limit + 1))
    pure $ if
      | B.length bytes > limit -> Left tooLarge
      | B.elem 0 bytes -> Left "That isn't a text file."
      | otherwise -> either (const (Left "That isn't a UTF-8 text file.")) Right (decodeUtf8' bytes)

-- | Text of a file from a line on, up to 'partBytes'.
readPart :: [Attached] -> Text -> Int -> IO (Either Text Text)
readPart = readPartUpTo partBytes

readPartUpTo :: Int -> [Attached] -> Text -> Int -> IO (Either Text Text)
readPartUpTo most folders name from = resolve folders name >>= \case
  Left why -> pure (Left why)
  Right path -> (>>= part) <$> textOf maxFileBytes path
  where
    part text =
      -- files written on Windows end their lines with CR LF
      let ls = map (\l -> fromMaybe l (T.stripSuffix "\r" l))
                 (T.lines (fromMaybe text (T.stripPrefix "\xFEFF" text)))
          first = max 1 from
          rest = drop (first - 1) ls
          sizes = scanl1 (+) (map ((+ 1) . B.length . encodeUtf8) rest)
          fit = length (takeWhile (<= most) sizes)
          shown = if fit == 0 then map (T.take (most `div` 4)) (take 1 rest) else take fit rest
          next = first + length shown
          -- said, so that a blank answer isn't taken for the file's contents
          beyond = first > 1 && null rest
          -- a line longer than one read is shown in part, and said to be
          cut = [ "[Only the start of line " <> number first <> " is shown: it is too long to read whole.]"
                | fit == 0, line : _ <- [rest], line /= T.concat shown ]
      in if beyond then Left ("Nothing to read from line " <> number first <> ": the file has "
           <> number (length ls) <> " lines.")
         else Right $ T.unlines (shown ++ cut) <>
           if next <= length ls
             then "[Lines " <> number first <> " to " <> number (next - 1) <> " of " <> number (length ls)
                  <> ". For more, read again with start_line " <> number next <> ".]"
             else ""
    number = T.pack . show

---------------------------------------------------------------- changing files

data Change
  = Create Text Text               -- ^ path, content
  | Rewrite Text Text
  | Replace Text Text Text Bool    -- ^ path, old, new, every occurrence

-- | A change worked out but not yet made.
data Plan = Plan
  { planName :: Text           -- ^ as the model named it, folder first
  , planFile :: FilePath
  , planOld :: Maybe Text      -- ^ Nothing for a new file
  , planNew :: Text
  }

-- | Where a file may be written: inside a writable folder, through no links.
-- The file and the folders above it need not exist yet.
target :: [Attached] -> Text -> IO (Either Text (Text, FilePath, Bool))
target folders given = case locate folders given of
  Left why -> pure (Left why)
  Right (_, a, parts)
    | not (writable a) -> pure (Left "That folder is attached read-only.")
    | null parts -> pure (Left "That is the folder itself, not a file.")
    | otherwise -> handle (\(_ :: IOException) -> pure (Left "That file can't be used.")) $ do
        top <- canonicalizePath (attachedPath a)
        let name = maybe "" fst (find ((== a) . snd) (labels folders))
            shown = T.pack (intercalate "/" (name : parts))
            walkDown here (part : rest) = do
              let next = here </> part
              there <- exists next
              link <- if there then pathIsSymbolicLink next else pure False
              folder <- doesDirectoryExist next
              if | link -> pure (Left "That is a link, and links aren't followed.")
                 | null rest && folder -> pure (Left "That is a folder.")
                 | null rest -> do
                     ok <- if there then inside top next else pure True
                     pure (if ok then Right (shown, next, there) else Left "That is outside the folder, or hidden.")
                 | there && not folder -> pure (Left "Part of that path is a file, not a folder.")
                 | there -> do
                     ok <- inside top next
                     if ok then walkDown next rest else pure (Left "That is outside the folder, or hidden.")
                 | otherwise -> walkDown next rest
            walkDown _ [] = pure (Left "The call needs a 'path' argument.")
        walkDown top parts
  where
    -- a broken link counts as there
    exists p = handle (\(_ :: IOException) -> pure False) $
      pathIsSymbolicLink p >>= \l -> if l then pure True else (||) <$> doesFileExist p <*> doesDirectoryExist p

planChange :: [Attached] -> Change -> IO (Either Text Plan)
planChange folders change = target folders path >>= \case
  Left why -> pure (Left why)
  Right (name, file, there) -> do
    old <- if there then fmap Just <$> textOf maxChangeBytes file else pure (Right Nothing)
    pure (old >>= \before -> Plan name file before <$> (after before >>= small))
  where
    path = case change of
      Create p _ -> p
      Rewrite p _ -> p
      Replace p _ _ _ -> p
    small t
      | B.length (encodeUtf8 t) > maxChangeBytes = Left "That would be more than 1 MB."
      | T.any (== '\0') t = Left "Only text can be written."
      | otherwise = Right t
    after before = case (change, before) of
      (Create _ content, Nothing) -> Right content
      (Create _ _, Just _) -> Left "That file already exists. Use single_find_and_replace or edit_existing_file."
      (_, Nothing) -> Left "There is no such file. Use create_new_file."
      (Rewrite _ content, Just t) -> Right (endings t content)
      (Replace _ from to every, Just t) ->
        let from' = endings t from
            times = if T.null from' then 0 else T.count from' t
            (a, b) = T.breakOn from' t
        in if | T.null from' -> Left "'old_string' can't be empty."
              | times == 0 -> Left "'old_string' isn't in the file. Read the file again and copy the text exactly."
              | times > 1 && not every ->
                  Left ("'old_string' is in the file " <> T.pack (show times)
                        <> " times. Include more of the text around it, or set replace_all.")
              | every -> Right (T.replace from' (endings t to) t)
              | otherwise -> Right (a <> endings t to <> T.drop (T.length from') b)
    -- keep a Windows file's line endings
    endings old new
      | "\r\n" `T.isInfixOf` old = T.replace "\n" "\r\n" (T.replace "\r\n" "\n" new)
      | otherwise = new

-- | Make a planned change, unless the file is no longer what it was planned on.
applyPlan :: [Attached] -> Plan -> IO (Either Text ())
applyPlan folders plan = target folders (planName plan) >>= \case
  Left why -> pure (Left why)
  Right (_, file, there)
    | file /= planFile plan -> pure changed
    | otherwise -> handle (\(e :: IOException) -> pure (Left ("It couldn't be written: " <> T.pack (displayException e)))) $ do
        now <- if there then fmap Just <$> textOf maxChangeBytes file else pure (Right Nothing)
        if now /= Right (planOld plan) then pure changed else do
          createDirectoryIfMissing True (takeDirectory file)
          -- written beside it and moved into place, so a link is replaced, never followed
          -- a file being replaced may be private, so its new text is too until it
          -- has the old one's permissions
          let open' = if there then openBinaryTempFile else openBinaryTempFileWithDefaultPermissions
          bracketOnError (open' (takeDirectory file) "hermit.tmp")
            (\(tmp, h) -> hClose h >> removeFile tmp)
            (\(tmp, h) -> do
              B.hPut h (encodeUtf8 (planNew plan))
              hClose h
              when there $ copyPermissions file tmp
              renameFile tmp file)
          pure (Right ())
  where changed = Left "The file changed while you were being asked. Read it again."

---------------------------------------------------------------- forgetting

-- | The history with everything that came from a folder taken out, for when you
-- detach one. The messages stay in place; their contents go.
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
    isFolderCall c = (part "function" c >>= part "name") `elem` map (Just . String)
      [ "ls", "list_files", "read_file", "file_glob_search", "grep_search", "view_diff"
      , "run_terminal_command", "create_new_file", "edit_existing_file", "single_find_and_replace" ]
    set key value (Object o) = Object (KM.insert key value o)
    set _ _ other = other
