{-# LANGUAGE LambdaCase, OverloadedStrings #-}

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
    let bad = catMaybes (checks ++ networkChecks)
    mapM_ putStrLn bad
    unless (null bad) exitFailure
    putStrLn "Sandbox checks passed."
  where
    quoted path = "'" <> T.pack path <> "'"
