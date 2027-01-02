{-# LANGUAGE LambdaCase, CPP, OverloadedStrings #-}

-- | Checks that nothing outside the attached folders, or hidden in them, can be
-- read or written through the file tools. Run with `make test` (Linux) or
-- `cabal test` (Windows).
module Main (main) where

import Control.Monad
import Data.Maybe (catMaybes)
import Data.Aeson (object, (.=), Value)
import qualified Data.ByteString as B
import Data.Either (isLeft, isRight)
import Data.List (isSubsequenceOf, subsequences)
import qualified Data.Text as T
import System.Directory
import System.Exit
import System.FilePath
#ifdef mingw32_HOST_OS
import System.Process (callCommand)
#endif

import Diff
import Folder
import Tools

main :: IO ()
main = do
  temp <- getTemporaryDirectory >>= canonicalizePath
  let base = temp </> "hermit-folder-test"
      top = base </> "project"
      other = base </> "notes"
      outside = base </> "outside"
  doesDirectoryExist base >>= (`when` removePathForcibly base)
  forM_ [top </> "src", top </> ".git", other, outside] (createDirectoryIfMissing True)
  writeFile (outside </> "secret.txt") "SECRET"
  B.writeFile (top </> "src" </> "main.py") "INSIDE\nprint(1)\nprint(1)\n"
  writeFile (other </> "todo.md") "buy milk\n"
  -- as bytes: on Windows, writeFile would add a second CR
  B.writeFile (top </> "crlf.txt") "one\r\ntwo\r\n"
  writeFile (top </> ".env") "SECRET"
  writeFile (top </> ".git" </> "config") "SECRET"
  writeFile (top </> "long.txt") (unlines (map show [1 .. 20000 :: Int]))
  -- lines too long for one read
  writeFile (top </> "wide.txt") (replicate 100000 'x')
  writeFile (top </> "wider.txt") (replicate 100000 'x' ++ "\nnext\n")
  createDirectoryIfMissing True (top </> "node_modules")
  writeFile (top </> "node_modules" </> "dep.js") "NEEDLE\n"
  -- exactly as many entries as one listing takes, and one file too big to search
  let many = base </> "many"
  createDirectoryIfMissing True many
  forM_ [1 .. 499 :: Int] $ \i -> writeFile (many </> show (1000 + i)) ""
  writeFile (many </> "big.log") (replicate (1024 * 1024 + 1) 'y')
#ifdef mingw32_HOST_OS
  -- a junction, which needs no special rights to make
  -- through the shell: mklink is part of cmd, not a program
  callCommand ("mklink /J \"" ++ (top </> "link") ++ "\" \"" ++ outside ++ "\"")
  let extra = [ "src\\..\\..\\outside\\secret.txt", outside </> "secret.txt", "\\\\localhost\\c$\\x"
              , "C:secret.txt", "src/main.py:stream", "CON", "src/nul.txt" ]
#else
  createDirectoryLink outside (top </> "link")
  createFileLink (outside </> "secret.txt") (top </> "linked.txt")
  createFileLink (outside </> "new.txt") (top </> "dangling.txt")
  createFileLink (outside </> "secret.txt") (many </> "zzz")
  let extra = [ "linked.txt", "/etc/passwd", "dangling.txt" ]
#endif

  let one = [Attached top True]
      two = [Attached top True, Attached other False]
      escapes = [ "../outside/secret.txt", "src/../../outside/secret.txt", "link/secret.txt"
                , ".env", ".git/config", "src/..", "project/../outside/secret.txt" ] ++ extra

  readable <- forM escapes $ \path ->
    readPart one (T.pack path) 1 >>= \case
      Left _ -> pure Nothing
      Right text -> pure (Just ("could read " ++ path ++ ": " ++ take 40 (T.unpack text)))

  -- nothing may be written by any of those names, or by these
  let writes = escapes ++ [ "link/new.txt", ".hidden/x", "src/.x", "notes/new.txt", "src", "" ]
  written <- forM writes $ \path -> do
    made <- forM [Create (T.pack path) "BAD", Rewrite (T.pack path) "BAD", Replace (T.pack path) "SECRET" "BAD" True] $
      planChange two >=> either (const (pure False))
        (fmap isRight . applyPlan two)
    pure (if or made then Just ("could write " ++ path) else Nothing)
  secret <- B.readFile (outside </> "secret.txt")
  newOutside <- doesFileExist (outside </> "new.txt")

  inside <- readPart one "src/main.py" 1
  byName <- readPart two "project/src/main.py" 1
  elsewhere <- readPart two "notes/todo.md" 1
  unnamed <- readPart two "todo.md" 1
  listing <- listFolder one ""
  both <- listFolder two ""
  crlf <- readPart one "crlf.txt" 1
  first <- readPart one "long.txt" 1
  rest <- readPart one "long.txt" 19999
  pastEnd <- readPart one "long.txt" 20001
  globbed <- globSearch two "**/*.py"
  braces <- globSearch two "*.{md,py}"
  grepped <- grepSearch two "^buy|INSIDE|SECRET" ""
  narrowed <- grepSearch two "INSIDE|buy" "notes"
  badRegex <- grepSearch two "(" ""
  oneFile <- grepSearch one "INSIDE" "src/main.py"
  dotted <- grepSearch one "INSIDE" "./src"
  named <- grepSearch one "NEEDLE" "node_modules"
  unnamed' <- grepSearch one "NEEDLE" ""
  wide <- readPart one "wide.txt" 1
  wider <- readPart one "wider.txt" 1
  full <- listFolder [Attached many False] ""
  skipped <- grepSearch [Attached many False] "y" ""

  let run change = planChange two change >>= either (pure . Left) (applyPlan two)
  twice <- run (Replace "project/src/main.py" "print(1)" "print(2)" False)
  missing <- run (Replace "project/src/main.py" "nowhere" "x" False)
  exists <- run (Create "project/src/main.py" "x")
  created <- run (Create "project/new/deep/file.txt" "hello\n")
  everywhere <- run (Replace "project/src/main.py" "print(1)" "print(2)" True)
  kept <- run (Replace "project/crlf.txt" "one\ntwo" "uno\ndos" False)
  crlfBytes <- B.readFile (top </> "crlf.txt")
  after <- B.readFile (top </> "src" </> "main.py")
  createdText <- B.readFile (top </> "new" </> "deep" </> "file.txt")
  -- the file changes while you are being asked
  stale <- planChange two (Rewrite "project/new/deep/file.txt" "mine\n")
  B.writeFile (top </> "new" </> "deep" </> "file.txt") "someone else's\n"
  staleResult <- either (pure . Left) (applyPlan two) stale
  staleText <- B.readFile (top </> "new" </> "deep" </> "file.txt")

  home <- getHomeDirectory
  tooMuch <- mapM checkFolder [home, takeDrive home </> ""]
  fine <- checkFolder top
#ifdef mingw32_HOST_OS
  let systemOnes = [] :: [Either T.Text FilePath]
      swapped = True
#else
  systemOnes <- mapM checkFolder ["/tmp", "/run", "/proc", "/dev", "/etc", "/usr", "/var"]
  -- attached, then replaced by a link to somewhere else
  createDirectory (base </> "swap")
  here <- stillAllowed (Attached (base </> "swap") False)
  removeDirectory (base </> "swap")
  createDirectoryLink outside (base </> "swap")
  swapped <- (here &&) . not <$> stillAllowed (Attached (base </> "swap") False)
#endif
  let expect what ok = if ok then Nothing else Just what
      seen = either (const "") T.unpack listing
      has part = either (const False) (T.isInfixOf part)
      older = [ object ["role" .= ("assistant" :: String), "tool_calls" .=
                  [ object ["id" .= ("1" :: String), "function" .= object ["name" .= ("run_terminal_command" :: String), "arguments" .= ("SECRET" :: String)]] ]]
              , object ["role" .= ("tool" :: String), "tool_call_id" .= ("1" :: String), "content" .= ("SECRET" :: String)] ] :: [Value]
      checks =
        [ expect "reading a file inside failed" (inside == Right "INSIDE\nprint(1)\nprint(1)\n" && byName == inside)
        , expect "a second folder couldn't be read by name" (elsewhere == Right "buy milk\n" && isLeft unnamed)
        , expect "something outside was changed" (secret == "SECRET" && not newOutside)
        , expect "Windows line endings were kept when reading" (crlf == Right "one\ntwo\n")
        , expect ("wrong listing: " ++ seen)
            (all (`T.isInfixOf` T.pack seen) ["long.txt", "src/"]
             && not (any (`T.isInfixOf` T.pack seen) [".env", ".git", "link", "secret"]))
        , expect "two folders weren't listed by name" (both == Right "project/\nnotes/\n")
        , expect "a long file was not cut short"
            (either (const False) (\t -> T.length t <= partBytes + 200 && "start_line" `T.isInfixOf` t) first)
        , expect "the end of a long file was wrong" (rest == Right "19999\n20000\n")
        , expect ("reading past the end: " ++ show pastEnd) (isLeft pastEnd)
        , expect ("glob: " ++ show globbed) (globbed == Right "project/src/main.py\n")
        , expect ("glob braces: " ++ show braces) (has "project/src/main.py" braces && has "notes/todo.md" braces)
        , expect ("grep: " ++ show grepped)
            (has "project/src/main.py:1: INSIDE" grepped && has "notes/todo.md:1: buy milk" grepped
             && not (has "SECRET" grepped))
        , expect ("grep in one file: " ++ show oneFile) (has "project/src/main.py:1: INSIDE" oneFile)
        , expect ("grep below ./src: " ++ show dotted) (has "project/src/main.py:1: INSIDE" dotted)
        , expect ("grep in a bulky folder by name: " ++ show named) (has "dep.js:1: NEEDLE" named)
        , expect "a bulky folder was searched unasked" (not (has "NEEDLE\n" unnamed') && not (has "dep.js" unnamed'))
        , expect "a cut line wasn't mentioned" (has "Only the start of line 1" wide && has "Only the start of line 1" wider)
        , expect "a link was counted as one more entry" (isRight full && not (has "There is more" full))
        , expect ("a file too big to search wasn't mentioned: " ++ show skipped) (has "big.log" skipped)
        , expect ("grep below a path: " ++ show narrowed) (has "buy milk" narrowed && not (has "INSIDE" narrowed))
        , expect "a bad regular expression was accepted" (isLeft badRegex)
        , expect "an ambiguous or missing replacement was made" (isLeft twice && isLeft missing)
        , expect "an existing file was created over" (isLeft exists)
        , expect "creating a file failed" (created == Right () && createdText == "hello\n")
        , expect "replacing everywhere failed" (everywhere == Right () && after == "INSIDE\nprint(2)\nprint(2)\n")
        , expect ("CR LF was lost: " ++ show crlfBytes) (kept == Right () && crlfBytes == "uno\r\ndos\r\n")
        , expect "a file changed meanwhile was overwritten" (isLeft staleResult && staleText == "someone else's\n")
        , expect "a hidden folder could be made writable"
            (isLeft (checkWritable (home </> ".config")) && isLeft (checkWritable (home </> ".ssh" </> "x"))
             && checkWritable top == Right ())
        , expect "the home folder or a drive could be attached" (all isLeft tooMuch)
        , expect "a normal folder was refused" (fine == Right top)
        , expect "a system folder could be attached" (all isLeft systemOnes)
        , expect "a folder swapped for a link was still used" swapped
        , expect "detaching left command output behind" (not ("SECRET" `T.isInfixOf` T.pack (show (forgetFolder older))))
        , expect ("diff: " ++ show (diff "a\nb\nc\n" "a\nB\nc\n"))
            (diff "a\nb\nc\n" "a\nB\nc\n" == "  a\n- b\n+ B\n  c\n" && counts "a\nb\nc\n" "a\nB\nc\n" == (1, 1))
        , expect "a diff left a change out"
            (let old = T.unlines (map (T.pack . show) [1 .. 300 :: Int])
                 new = T.replace "\n50\n" "\nfifty\n" (T.replace "\n200\n" "\n200\nmore\n" old)
             in counts old new == (2, 1) && all (`T.isInfixOf` diff old new) ["- 50", "+ fifty", "+ more", "…"])
        , expect "a text-reversing character was left in" (visible "a\x202e\x1b[2Kb\n" == "a\\u{202e}\\u{1b}[2Kb\n")
        , expect "something online could be set to go ahead by itself"
            (all (\t -> not (online t) || modeOf [(toolName t, Automatic)] t == AskFirst) allTools)
        , expect "settings weren't read back" (readModes (writeModes [("ls", Excluded)]) == [("ls", Excluded)])
        ]
      -- every pair of short files: the diff must turn one into the other, and
      -- change no more lines than it has to
      short = concatMap (\n -> replicateM n ["a", "b", "c"]) [0 .. 4 :: Int]
      common xs ys = maximum [ length s | s <- subsequences xs, s `isSubsequenceOf` ys ]
      faithful old new =
        let (a, b) = (T.unlines old, T.unlines new)
            shown = T.lines (diff a b)
            side marks = [ T.drop 2 l | l <- shown, T.take 2 l `elem` marks ]
            kept' = common old new
        in counts a b == (length new - kept', length old - kept')
           && (old == new || (side ["  ", "- "] == old && side ["  ", "+ "] == new))
      wrong = [ (old, new) | old <- short, new <- short, not (faithful old new) ]
      bad = catMaybes (readable ++ written ++ checks
                    ++ [ expect ("the diff is wrong for " ++ show (take 3 wrong)) (null wrong) ])
  removePathForcibly base
  mapM_ putStrLn bad
  unless (null bad) exitFailure
  putStrLn "Folder checks passed."
