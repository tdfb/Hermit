{-# LANGUAGE OverloadedStrings #-}

-- | The tools a model can be offered, and how much say you have over each.
module Tools
  ( Mode (..), Tool (..), allTools, findTool, modeOf, choices, readModes, writeModes
  , spec, modeLabel
  ) where

import Data.Aeson
import qualified Data.Aeson.Key as Key
import Data.Text (Text)
import qualified Data.Text as T

data Mode = Automatic | AskFirst | Excluded deriving (Eq, Show)

data Tool = Tool
  { toolName :: Text
  , usual :: Mode
  , online :: Bool     -- ^ reaches the internet: always asks, whatever else
  , summary :: Text    -- ^ for you, in the settings
  , about :: Text      -- ^ for the model
  , fields :: [(Text, Text, Text, Bool)]  -- ^ name, type, what it is, required
  }

allTools :: [Tool]
allTools =
  [ Tool "ls" Automatic False "List files in the attached folders"
      "List the files in an attached folder."
      [ ("path", "string", "Folder or subfolder; leave out for the top", False) ]
  , Tool "read_file" Automatic False "Read a file"
      "Read a text file in an attached folder."
      [ ("path", "string", "Path starting with the folder's name", True)
      , ("start_line", "integer", "First line to read; leave out to start at the top", False) ]
  , Tool "file_glob_search" Automatic False "Find files by name"
      "Find files by a pattern such as *.hs or src/**/*.py."
      [ ("pattern", "string", "Glob pattern", True) ]
  , Tool "grep_search" Automatic False "Search inside files"
      "Search the text of files with a regular expression (POSIX extended)."
      [ ("pattern", "string", "Regular expression", True)
      , ("path", "string", "Only search below this; leave out for everything", False) ]
  , Tool "view_diff" Automatic False "Show uncommitted git changes"
      "Show a folder's uncommitted git changes."
      [ ("path", "string", "Folder name; leave out for the first", False) ]
  , Tool "create_new_file" AskFirst False "Create a file"
      "Create a file that does not exist yet."
      [ ("path", "string", "Path starting with the folder's name", True)
      , ("content", "string", "The whole content", True) ]
  , Tool "single_find_and_replace" AskFirst False "Replace text in a file"
      "Replace an exact piece of text in a file. Read the file first."
      [ ("path", "string", "Path starting with the folder's name", True)
      , ("old_string", "string", "Exact text to replace, unique in the file", True)
      , ("new_string", "string", "Text to put there", True)
      , ("replace_all", "boolean", "Replace every occurrence", False) ]
  , Tool "edit_existing_file" AskFirst False "Rewrite a file"
      "Replace the whole content of an existing file. Prefer single_find_and_replace for small changes. \
      \Give the complete new content: never leave parts out."
      [ ("path", "string", "Path starting with the folder's name", True)
      , ("content", "string", "The complete new content", True) ]
  , Tool "run_terminal_command" AskFirst False "Run a command in the sandbox"
      "Run a bash command in a sandbox that sees only the system's programs and the attached folders. \
      \Nothing is remembered between commands. There is no sudo. There is no network unless you set \
      \network to true, which the user must approve every time."
      [ ("command", "string", "The command", True)
      , ("network", "boolean", "True only if the command cannot work without the internet", False) ]
  , Tool "fetch_url_content" AskFirst True "Read a web page"
      "Read one web page with an HTTP GET. The user must approve every request."
      [ ("url", "string", "Full http or https address", True) ]
  , Tool "search_web" AskFirst True "Search the web (needs SearXNG)"
      "Search the web. The user must approve every search. Use only when really needed."
      [ ("query", "string", "What to search for", True) ]
  , Tool "read_skill" AskFirst False "Read one of your skill files"
      "Read the instructions of one of the user's skills."
      [ ("name", "string", "The skill's name", True) ]
  ]

findTool :: Text -> Maybe Tool
findTool name = case [ t | t <- allTools, toolName t == name ] of
  (t : _) -> Just t
  [] -> Nothing

-- | What may be chosen for a tool. Nothing that reaches the internet can be
-- set to go ahead by itself.
choices :: Tool -> [Mode]
choices t = [ Automatic | not (online t) ] ++ [ AskFirst, Excluded ]

modeOf :: [(Text, Mode)] -> Tool -> Mode
modeOf chosen t = case lookup (toolName t) chosen of
  Just m | m `elem` choices t -> m
  _ -> usual t

modeLabel :: Mode -> Text
modeLabel Automatic = "Automatic"
modeLabel AskFirst = "Ask First"
modeLabel Excluded = "Excluded"

-- | The settings file: one "tool=mode" to a line. Anything else is ignored.
readModes :: Text -> [(Text, Mode)]
readModes text =
  [ (name, mode) | line <- T.lines text
  , let (name, rest) = T.breakOn "=" (T.strip line)
  , Just mode <- [lookup (T.drop 1 rest) [ (T.pack (show m), m) | m <- [Automatic, AskFirst, Excluded] ]] ]

writeModes :: [(Text, Mode)] -> Text
writeModes = T.unlines . map (\(name, mode) -> name <> "=" <> T.pack (show mode))

-- | The tool as the model server wants it described.
spec :: Tool -> Value
spec t = object
  [ "type" .= ("function" :: Text)
  , "function" .= object
      [ "name" .= toolName t, "description" .= about t
      , "parameters" .= object
          [ "type" .= ("object" :: Text)
          , "properties" .= object
              [ Key.fromText name .= object ["type" .= kind, "description" .= what] | (name, kind, what, _) <- fields t ]
          , "required" .= [ name | (name, _, _, True) <- fields t ] ] ] ]
