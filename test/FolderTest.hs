{-# LANGUAGE CPP, OverloadedStrings #-}

-- | Checks that nothing outside an attached folder, or hidden in it, can be
-- read through it. Run with `make test` (Linux) or `cabal test` (Windows).
module Main (main) where

import Control.Monad
import qualified Data.ByteString as B
import qualified Data.Text as T
import System.Directory
import System.Exit
import System.FilePath
#ifdef mingw32_HOST_OS
import System.Process (callCommand)
#endif

import Folder

main :: IO ()
main = do
  temp <- getTemporaryDirectory >>= canonicalizePath
  let base = temp </> "hermit-folder-test"
      top = base </> "project"
      outside = base </> "outside"
  doesDirectoryExist base >>= (`when` removePathForcibly base)
  forM_ [top </> "src", top </> ".git", outside] (createDirectoryIfMissing True)
  writeFile (outside </> "secret.txt") "SECRET"
  writeFile (top </> "src" </> "main.py") "INSIDE\n"
  -- as bytes: on Windows, writeFile would add a second CR
  B.writeFile (top </> "crlf.txt") "one\r\ntwo\r\n"
  writeFile (top </> ".env") "SECRET"
  writeFile (top </> ".git" </> "config") "SECRET"
  writeFile (top </> "long.txt") (unlines (map show [1 .. 20000 :: Int]))
#ifdef mingw32_HOST_OS
  -- a junction, which needs no special rights to make
  -- through the shell: mklink is part of cmd, not a program
  callCommand ("mklink /J \"" ++ (top </> "link") ++ "\" \"" ++ outside ++ "\"")
  let extra = [ "src\\..\\..\\outside\\secret.txt", outside </> "secret.txt", "\\\\localhost\\c$\\x"
              , "C:secret.txt", "src/main.py:stream", "CON", "src/nul.txt" ]
#else
  createDirectoryLink outside (top </> "link")
  createFileLink (outside </> "secret.txt") (top </> "linked.txt")
  let extra = [ "linked.txt", "/etc/passwd" ]
#endif

  failures <- forM
    ([ "../outside/secret.txt", "src/../../outside/secret.txt", "link/secret.txt"
     , ".env", ".git/config", "src/.." ] ++ extra) $ \path ->
      readPart top (T.pack path) 1 >>= \result -> case result of
        Left _ -> pure Nothing
        Right text -> pure (Just ("could read " ++ path ++ ": " ++ take 40 (T.unpack text)))

  inside <- readPart top "src/main.py" 1
  listing <- listFolder top ""
  crlf <- readPart top "crlf.txt" 1
  first <- readPart top "long.txt" 1
  rest <- readPart top "long.txt" 19999
  home <- getHomeDirectory
  tooMuch <- mapM checkFolder [home, takeDrive home </> ""]
  fine <- checkFolder top
  let expect what ok = if ok then Nothing else Just what
      seen = either (const "") T.unpack listing
      checks =
        [ expect "reading a file inside failed" (inside == Right "INSIDE\n")
        , expect "Windows line endings were kept" (crlf == Right "one\ntwo\n")
        , expect ("wrong listing: " ++ seen)
            (all (`T.isInfixOf` T.pack seen) ["long.txt", "src/"]
             && not (any (`T.isInfixOf` T.pack seen) [".env", ".git", "link", "secret"]))
        , expect "a long file was not cut short"
            (either (const False) (\t -> T.length t <= partBytes + 200 && "start_line" `T.isInfixOf` t) first)
        , expect "the end of a long file was wrong" (rest == Right "19999\n20000\n")
        , expect "the home folder or a drive could be attached" (all (either (const True) (const False)) tooMuch)
        , expect "a normal folder was refused" (fine == Right top)
        ]
      bad = [ why | Just why <- failures ++ checks ]
  removePathForcibly base
  mapM_ putStrLn bad
  unless (null bad) exitFailure
  putStrLn "Folder checks passed."
