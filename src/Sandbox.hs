{-# LANGUAGE LambdaCase, OverloadedStrings, ScopedTypeVariables #-}

-- | Running a command for the model, shut inside bubblewrap. It sees the
-- system's programs and the folders you attached, and nothing else of yours.
-- It has no network unless you allowed it for that one command. Linux only:
-- elsewhere 'findSandbox' finds nothing.
module Sandbox
  ( Sandbox, findSandbox, Command (..), Outcome (..), runSandboxed, networkFilter
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Maybe (isNothing)
import Data.Bits
import qualified Data.ByteString as B
import Data.ByteString.Builder
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word
import System.Directory
import System.Environment (lookupEnv)
import System.Exit
import System.FilePath
import System.IO
import System.Process
import System.Timeout

newtype Sandbox = Sandbox FilePath  -- ^ bubblewrap

-- | Nothing if bubblewrap is missing or the system won't let it work.
findSandbox :: IO (Maybe Sandbox)
findSandbox = findExecutable "bwrap" >>= \case
  Nothing -> pure Nothing
  Just bwrap -> do
    let trial = Command "true" [] "/tmp" False 10
    handle (\(_ :: IOException) -> pure Nothing) $
      runSandboxed (Sandbox bwrap) trial >>= \case
        Finished ExitSuccess _ -> pure (Just (Sandbox bwrap))
        _ -> pure Nothing

data Command = Command
  { script :: Text                     -- ^ given to bash
  , binds :: [(FilePath, Bool)]        -- ^ folders, and whether it may write
  , startIn :: FilePath
  , networked :: Bool
  , seconds :: Int
  }

data Outcome = Finished ExitCode Text | TimedOut Text

keptBytes :: Int
keptBytes = 12 * 1024  -- from each end of long output

arguments :: Command -> IO [String]
arguments c = do
  links <- fmap concat $ forM ["bin", "sbin", "lib", "lib32", "lib64"] $ \name -> do
    let path = "/" </> name
    there <- doesDirectoryExist path
    if not there then pure [] else do
      link <- pathIsSymbolicLink path
      if link then (\to -> ["--symlink", to, path]) <$> getSymbolicLinkTarget path
              else pure ["--ro-bind", path, path]
  folders <- fmap concat $ forM (binds c) $ \(path, write) -> do
    guarded <- if write then guardGit (path </> ".git") else pure []
    pure ([if write then "--bind" else "--ro-bind", path, path] ++ guarded)
  pure $
    ["--unshare-all", "--die-with-parent", "--new-session", "--clearenv"]
    ++ (if networked c then ["--share-net", "--seccomp", "3"] else [])
    ++ ["--ro-bind", "/usr", "/usr", "--ro-bind", "/etc", "/etc"] ++ links
    -- Ubuntu's GHC keeps its list of packages here, outside /usr
    ++ ["--ro-bind-try", "/var/lib/ghc", "/var/lib/ghc"]
    ++ ["--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp", "--dir", "/tmp/home"]
    -- where /etc/resolv.conf points on Ubuntu
    ++ (if networked c then ["--ro-bind-try", "/run/systemd/resolve", "/run/systemd/resolve"] else [])
    ++ ["--setenv", "HOME", "/tmp/home", "--setenv", "LANG", "C.UTF-8"
       , "--setenv", "PATH", "/usr/local/bin:/usr/bin:/bin:/usr/local/sbin:/usr/sbin:/sbin"]
    ++ folders
    ++ ["--chdir", startIn c, "--", "/bin/bash", "-c", T.unpack (script c)]

-- | Git runs what its config and hooks name, outside the sandbox, the next
-- time you use it, so a command mustn't change them. Making .git itself a mount
-- stops it being renamed out of the way and replaced.
guardGit :: FilePath -> IO [String]
guardGit git = do
  folder <- doesDirectoryExist git
  file <- doesFileExist git
  if not folder
    then pure (if file then ["--ro-bind", git, git] else [])
    else do
      -- an absent one could be made by the command, so it is there first
      createDirectoryIfMissing False (git </> "hooks")
      config <- doesFileExist (git </> "config")
      pure $ ["--bind", git, git, "--ro-bind", git </> "hooks", git </> "hooks"]
        ++ (if config then ["--ro-bind", git </> "config", git </> "config"] else [])

-- | Run to the end, or until the time is up. Killing the calling thread kills
-- the command and everything it started.
runSandboxed :: Sandbox -> Command -> IO Outcome
runSandboxed (Sandbox bwrap) c = do
  args <- arguments c
  withFilter (networked c) $ \filterFile -> do
    -- a shell only to join the two outputs and to open the filter
    let wrapper = "f=$1; shift; exec \"$@\" 2>&1 3<\"$f\" </dev/null"
        process = (proc "/bin/sh" (["-c", wrapper, "sh", filterFile, bwrap] ++ args))
          { std_out = CreatePipe }
    withCreateProcess process $ \_ output _ handle' -> case output of
      Nothing -> throwIO (userError "the sandbox couldn't be started")
      Just out -> do
        hSetBinaryMode out True
        kept <- newMVar (B.empty, B.empty, 0 :: Int)  -- start, end, total
        let collect = do
              piece <- B.hGetSome out 4096
              unless (B.null piece) $ do
                modifyMVar_ kept $ \(start, end, total) -> do
                  let (more, rest) = B.splitAt (keptBytes - B.length start) piece
                      joined = end <> rest
                  pure ( start <> more
                       , B.drop (B.length joined - keptBytes) joined
                       , total + B.length piece )
                collect
        finished <- timeout (seconds c * 1000000) (collect >> waitForProcess handle')
        when (isNothing finished) (terminateProcess handle')
        (start, end, total) <- readMVar kept
        let dropped = total - B.length start - B.length end
            text = decode start
              <> (if dropped > 0 then "\n[… " <> T.pack (show dropped) <> " bytes left out …]\n" else "")
              <> decode end
        pure (maybe (TimedOut text) (`Finished` text) finished)
  where
    decode = T.filter (/= '\0') . decodeUtf8With lenientDecode

-- | Give the shell a file to open as descriptor 3: the filter, or nothing.
withFilter :: Bool -> (FilePath -> IO a) -> IO a
withFilter False use = use "/dev/null"
withFilter True use = do
  place <- lookupEnv "XDG_RUNTIME_DIR" >>= maybe getTemporaryDirectory pure
  bracket (openBinaryTempFile place "hermit.bpf")
    (\(path, h) -> hClose h >> removeFile path)
    (\(path, h) -> B.hPut h networkFilter >> hClose h >> use path)

-- | A seccomp filter for commands that have the network. Sharing the network
-- also shares the system's "abstract" Unix sockets, which lead to the desktop
-- (X11, D-Bus), and reaches things like Bluetooth. So the only sockets that can
-- be made are internet ones (and netlink, which name lookups need). Socket
-- pairs, which programs use to talk to their own children, must be streams:
-- a datagram one could be pointed at somebody else's socket. x86_64 only.
networkFilter :: B.ByteString
networkFilter = BL.toStrict (toLazyByteString (foldMap instruction program))
  where
    instruction (code, yes, no, k) =
      word16LE code <> word8 yes <> word8 no <> word32LE k
    load = 0x20; equals = 0x15; atLeast = 0x35; andWith = 0x54; answer = 0x06
    allow = 0x7fff0000
    deny = 0x00050000 .|. 1  -- fail with "operation not permitted"
    program :: [(Word16, Word8, Word8, Word32)]
    program =
      [ (load, 0, 0, 4)                -- 0: which architecture
      , (equals, 1, 0, 0xc000003e)     -- 1: x86_64, or
      , (answer, 0, 0, deny)           -- 2:   nothing (32-bit calls)
      , (load, 0, 0, 0)                -- 3: which system call
      , (atLeast, 15, 0, 0x40000000)   -- 4: the x32 numbering: deny
      , (equals, 14, 0, 425)           -- 5: io_uring_setup: deny
      , (equals, 0, 6, 41)             -- 6: socket?
      , (load, 0, 0, 16)               -- 7:   its family:
      , (equals, 3, 0, 2)              -- 8:   IPv4,
      , (equals, 2, 0, 10)             -- 9:   IPv6
      , (equals, 1, 0, 16)             -- 10:  and netlink are allowed
      , (answer, 0, 0, deny)           -- 11
      , (answer, 0, 0, allow)          -- 12
      , (equals, 0, 5, 53)             -- 13: socketpair? if not, allow
      , (load, 0, 0, 24)               -- 14:  its type,
      , (andWith, 0, 0, 0xf)             -- 15:  without the flags:
      , (equals, 2, 0, 1)              -- 16:  stream
      , (equals, 1, 0, 5)              -- 17:  and seqpacket are allowed
      , (answer, 0, 0, deny)           -- 18
      , (answer, 0, 0, allow)          -- 19
      , (answer, 0, 0, deny)           -- 20
      ]
