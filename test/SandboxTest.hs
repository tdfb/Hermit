{-# LANGUAGE LambdaCase, OverloadedStrings, ScopedTypeVariables #-}

-- | Checks what a sandboxed command can and can't reach. Run with `make test`.
-- Needs bubblewrap; does nothing where that can't start.
module Main (main) where

import Control.Exception
import Control.Monad
import Data.Maybe (catMaybes)
import qualified Data.Text as T
import System.Directory
import System.Exit
import System.FilePath
import System.IO (hGetLine)
import System.Process

import Sandbox

main :: IO ()
main = findSandbox >>= \case
  Nothing -> putStrLn "Sandbox checks skipped: bubblewrap isn't working here."
  Just box -> do
    home <- getHomeDirectory
    -- not under /tmp, which the sandbox replaces with its own
    base <- (</> "build/test/sandbox") <$> getCurrentDirectory
    removePathForcibly base
    let open' = base </> "write"
        shut = base </> "read"
        outside = base </> "outside"
    forM_ [open' </> ".git" </> "hooks", shut, outside] (createDirectoryIfMissing True)
    writeFile (outside </> "secret") "SECRET"
    writeFile (open' </> ".git" </> "config") "[core]\n"
    createFileLink (outside </> "secret") (open' </> "link")

    let run net secs text = runSandboxed box (Command text [(open', True), (shut, False)] open' net secs)
        output net text = run net 30 text >>= \case
          Finished _ out -> pure out
          TimedOut out -> pure ("timed out\n" <> out)
          NotRun why -> pure why
        says what text good = do
          out <- output False text
          pure (if good out then Nothing else Just (what ++ ": " ++ T.unpack (T.take 300 out)))
        -- a listener on this computer, to try to reach
        listener = "import socket,sys,time\ns=socket.socket(); s.bind(('127.0.0.1',0)); s.listen(8)\n\
                   \print(s.getsockname()[1], flush=True); time.sleep(60)"
        probe = "python3 -c 'import socket\n\
                \for f,k in ((\"AF_UNIX\",1),(\"AF_INET\",1)):\n\
                \  try: socket.socket(getattr(socket,f),k); print(f,\"yes\")\n\
                \  except OSError: print(f,\"no\")\n\
                \try: socket.socketpair(socket.AF_UNIX, socket.SOCK_DGRAM); print(\"pair yes\")\n\
                \except OSError: print(\"pair no\")'"

    checks <- sequence
      [ says "the home folder or another outside folder is visible"
          ("ls " <> quoted home <> " " <> quoted outside <> "; cat link") (not . ("SECRET" `T.isInfixOf`))
      , says "couldn't write in a read and write folder" "echo hi > made && cat made" (== "hi\n")
      , says "could write in a read-only folder" "echo x > ../read/made || echo refused" ("refused" `T.isInfixOf`)
      , says "could write a program folder" "touch /usr/hermit-x || echo refused" ("refused" `T.isInfixOf`)
      , says "could change .git/config" "echo x >> .git/config || echo refused" ("refused" `T.isInfixOf`)
      , says "could add a git hook" "echo x > .git/hooks/post-commit || echo refused" ("refused" `T.isInfixOf`)
      , says "could swap .git for another" "mv .git old && echo swapped || echo refused" (\out -> "refused" `T.isInfixOf` out && not ("swapped" `T.isInfixOf` out))
      , says "environment was passed in" "env" (\out -> not (any (`T.isInfixOf` out) ["DBUS", "XDG_RUNTIME", "DISPLAY", "SSH_"]))
      , says "GHC couldn't find its packages"
          "if command -v ghc-pkg >/dev/null; then ghc-pkg list --global >/dev/null && echo found; else echo found; fi"
          (== "found\n")
      , says "long output wasn't cut" "seq 200000" (\out -> T.length out < 30000 && "left out" `T.isInfixOf` out && "200000" `T.isInfixOf` out)
      , run False 2 "echo before; setsid sleep 47.11 & sleep 20" >>= \case
          TimedOut out | "before" `T.isInfixOf` out -> pure Nothing
          _ -> pure (Just "the time limit didn't stop a command")
      , readProcessWithExitCode "pgrep" ["-f", "^sleep 47\\.11$"] "" >>= \(code, _, _) ->
          pure (if code == ExitSuccess then Just "a process outlived the time limit" else Nothing)
      ]

    networkChecks <- bracket
      (createProcess (proc "python3" ["-c", listener]) { std_out = CreatePipe })
      (\(_, _, _, p) -> terminateProcess p >> void (waitForProcess p))
      (\(_, out, _, _) -> do
          port <- maybe (fail "no listener") hGetLine out
          let reach = "(exec 3<>/dev/tcp/127.0.0.1/" <> T.pack port <> ") 2>/dev/null && echo reached || echo cut off"
          offline <- output False reach
          online <- output True (reach <> "; " <> probe)
          pure [ if offline == "cut off\n" then Nothing else Just "an offline command reached this computer"
               , if online == "reached\nAF_UNIX no\nAF_INET yes\npair no\n" then Nothing
                 else Just ("the network filter let through the wrong things: " ++ T.unpack online) ])

    removePathForcibly base
    linkChecks <- escapes box base
    removePathForcibly base
    let bad = catMaybes (checks ++ networkChecks ++ linkChecks)
    mapM_ putStrLn bad
    unless (null bad) exitFailure
    putStrLn "Sandbox checks passed."
  where
    quoted path = "'" <> T.pack path <> "'"

-- | Ways a command might use what it can write to reach further, each from a
-- fresh start: a project folder with a file beside it that isn't attached.
escapes :: Sandbox -> FilePath -> IO [Maybe String]
escapes box base = sequence
  [ fresh "a .git link to the folder above was followed" $ \run -> do
      _ <- run [(project, True)] "ln -s .. .git"
      out <- run [(project, True)] "cat .git/private; echo x > .git/planted"
      planted <- doesFileExist (above </> "planted")
      pure (not ("SECRET" `T.isInfixOf` out) && not planted)
  , fresh "a link in place of a nested folder was followed" $ \run -> do
      createDirectoryIfMissing True (project </> "a/b")
      let both = [(project, True), (project </> "a/b", True)]
      _ <- run both "mv a old && mkdir a && ln -s ../.. a/b"
      out <- run both "cat a/b/private; echo x > a/b/planted"
      planted <- doesFileExist (above </> "planted")
      pure (not ("SECRET" `T.isInfixOf` out) && not planted)
  , fresh "a .git/hooks link was followed" $ \run -> do
      repository
      removeDirectoryRecursive (project </> ".git/hooks")
      createDirectoryLink "../.." (project </> ".git/hooks")
      out <- run [(project, True)] "cat .git/hooks/private"
      pure (not ("SECRET" `T.isInfixOf` out))
  , fresh "a read-only folder inside a writable one could be written" $ \run -> do
      createDirectoryIfMissing True (project </> "keep")
      _ <- run [(project </> "keep", False), (project, True)] "touch keep/x"
      not <$> doesFileExist (project </> "keep/x")
  , fresh "a command could make a .git where there was none" $ \run -> do
      _ <- run [(project, True)] "mkdir -p .git/hooks; echo '[core]' > .git/config; echo x > .git/hooks/post-checkout; git init -q"
      not <$> doesDirectoryExist (project </> ".git")
  , fresh "an empty .git was left behind or could be filled" $ \run -> do
      createDirectoryIfMissing True (project </> ".git")
      _ <- run [(project, True)] "git init -q; touch .git/HEAD"
      not <$> doesDirectoryExist (project </> ".git")
  , fresh "a command could point git's settings somewhere else" $ \run -> do
      repository
      _ <- run [(project, True)] "echo ../evil > .git/commondir; echo '[core]' > .git/config.worktree"
      (&&) <$> (not <$> doesFileExist (project </> ".git/commondir"))
           <*> (not <$> doesFileExist (project </> ".git/config.worktree"))
  , fresh "a repository with no config could be given one" $ \run -> do
      repository
      removeFile (project </> ".git/config")
      _ <- run [(project, True)] "echo '[core]' > .git/config"
      (== "") <$> readFile (project </> ".git/config")
  , fresh "a file in place of .git/hooks stopped every command" $ \run -> do
      repository
      removeDirectoryRecursive (project </> ".git/hooks")
      writeFile (project </> ".git/hooks") ""
      (== "ok\n") <$> run [(project, True)] "echo ok"
  , fresh "git commit stopped working" $ \run -> do
      repository
      out <- run [(project, True)]
        "echo a > f && git add f && git -c user.name=n -c user.email=a@b commit -qm x && echo committed"
      pure ("committed" `T.isInfixOf` out)
  , fresh "a character was broken where long output is split" $ \run -> do
      whole <- run [(project, True)] "python3 -c 'print(\"a\"*12287 + \"\\u00e9END\")'"
      cut <- run [(project, True)] "python3 -c 'print(\"\\u00e9\"*40000 + \"END\")'"
      pure (not (T.any (== '\65533') (whole <> cut)) && "\233END" `T.isInfixOf` whole && "left out" `T.isInfixOf` cut)
  ]
  where
    above = base </> "home"
    project = above </> "project"
    repository = callProcess "git" ["init", "-q", "--template=", project]
      >> createDirectoryIfMissing True (project </> ".git/hooks")
      >> writeFile (project </> ".git/config") "[core]\n\trepositoryformatversion = 0\n"
    fresh name act = do
      removePathForcibly base
      createDirectoryIfMissing True project
      writeFile (above </> "private") "SECRET"
      let run folders text = runSandboxed box (Command text folders project False 30) >>= \case
            Finished _ out -> pure out
            TimedOut out -> pure out
            NotRun why -> pure why
      ok <- try (act run)
      pure $ case ok of
        Right True -> Nothing
        Right False -> Just name
        Left (e :: IOException) -> Just (name ++ ": " ++ show e)
