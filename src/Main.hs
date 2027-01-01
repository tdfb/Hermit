{-# LANGUAGE CPP, LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Hermit: a small chat window for models served on this computer.
-- The layout follows Open WebUI: saved chats on the left, conversation on the right.
module Main (main) where

import Control.Concurrent
import Control.Monad
import Data.GI.Base
import qualified Data.Text as T
import qualified GI.Gtk as Gtk
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)
#ifdef mingw32_HOST_OS
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
#endif

import Store
import Theme
import Vault
import Widgets

import Window.Build
import Window.Conversation
import Window.Models
import Window.Sidebar
import Window.State

-- Ollama, LM Studio, then llama-server. Pass a port on the command line to use
-- only that one.
defaultPorts :: [Int]
defaultPorts = [11434, 1234, 8080]

-- | Under Wine, text drawn the Windows way comes out garbled, so have Pango use
-- its fontconfig renderer there. A value the user has set is kept. GLib sets it,
-- so that the C runtime GTK reads from sees it. Must run before GTK starts.
useReadableTextOnWine :: IO ()
#ifdef mingw32_HOST_OS
foreign import ccall unsafe "GetModuleHandleA" getModuleHandle :: CString -> IO (Ptr ())
foreign import ccall unsafe "GetProcAddress" getProcAddress :: Ptr () -> CString -> IO (Ptr ())
foreign import ccall unsafe "g_setenv" gSetenv :: CString -> CString -> CInt -> IO CInt

useReadableTextOnWine = do
  ntdll <- withCString "ntdll.dll" getModuleHandle
  when (ntdll /= nullPtr) $ do
    -- only Wine's ntdll has this
    wine <- withCString "wine_get_version" (getProcAddress ntdll)
    when (wine /= nullPtr) $
      withCString "PANGOCAIRO_BACKEND" $ \name ->
        withCString "fc" $ \value -> void (gSetenv name value 0)
#else
useReadableTextOnWine = pure ()
#endif

main :: IO ()
main = do
  args <- getArgs
  ports <- case args of
    [] -> pure defaultPorts
    [p] | Just n <- readMaybe p, n > 0, n < 65536 -> pure [n]
    _ -> die "usage: hermit [port]"
  useReadableTextOnWine
  _ <- Gtk.init Nothing
  -- Otherwise a message's whole text gets selected when it takes focus.
  Gtk.settingsGetDefault >>= mapM_ (\s -> set s [#gtkLabelSelectOnFocus := False])
  themer <- newThemer
  loadTheme >>= applyTheme themer
  openKey >>= \result -> case result of
    Left problem -> alert problem
    Right key -> do
      old <- hasPassphraseVault
      if not old then start ports themer key else
        askOldPassphrase >>= mapM_ (\previous -> do
          rekey previous key
          removePassphraseVault
          start ports themer key)

start :: [Int] -> Themer -> Key -> IO ()
start ports themer key = do
  (saved, unreadable) <- loadChats key
  app <- build themer key saved
  when (unreadable > 0) $
    #setText (status app) (T.pack (show unreadable) <> " saved chat(s) couldn't be opened; their files were left alone.")
  refreshList app
  _ <- forkIO (discover app ports)
  #showAll (window app)
  #hide (showSidebar app)
  render app
  #grabFocus (input app)
  Gtk.main
