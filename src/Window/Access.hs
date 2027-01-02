{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | What a chat has been given: folders, commands and tool settings.
module Window.Access (showChips, chooseFolder, setCommands, granted, chooseTools) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Time
import Data.List (stripPrefix)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified GI.Gtk as Gtk
import System.Directory (getHomeDirectory)
import System.FilePath ((</>))

import Folder (Attached (..), checkFolder, checkWritable, forgetFolder)
import Settings
import Room
import Store
import Tools
import Transcript (smallButton)
import Widgets

import Window.State
import Window.Usage

-- | Show what this chat has been given: its folders, and whether it may run
-- commands.
showChips :: App -> IO ()
showChips app = do
  c <- readIORef (current app)
  running <- readIORef (worker app)
  home <- getHomeDirectory
  #getChildren (chips app) >>= mapM_ #destroy
  forM_ (chatFolders c) $ \a -> do
    let path = attachedPath a
        short = case stripPrefix home path of
          Just rest@(s : _) | s `elem` ['/', '\\'] -> "~" <> rest
          _ -> path
    row <- hbox 6
    styled "folderchip" row
    picture <- new Gtk.Image [#iconName := "folder-symbolic"]
    name <- new Gtk.Label [#label := T.pack short, #ellipsize := toEnum 2, #maxWidthChars := 60, #tooltipText := T.pack path]
    access <- smallButton
      (if writable a then "document-edit-symbolic" else "changes-prevent-symbolic")
      (if writable a then "Click to make it read-only" else "Click to let the model change files here")
      (toggleWrite app a)
    set access [#label := if writable a then "Read and write" else "Read-only"]
    remove <- iconButton "window-close-symbolic" "Remove the folder from this chat"
    _ <- on remove #clicked $ setFolders app (filter (/= a) (chatFolders c))
    forM_ [Gtk.toWidget picture, Gtk.toWidget name, Gtk.toWidget access, Gtk.toWidget remove] $ \w ->
      w >>= \widget -> #packStart row widget False False 0
    #packStart (chips app) row False False 0
    set row [#sensitive := isNothing running]
    #showAll row
  set (chips app) [#visible := not (null (chatFolders c))]
  writeIORef (showing app) True
  let able = isJust (boxed app)
      enabled = able && chatCommands c
  set (commandsOn app) [#active := enabled, #label := if enabled then "Commands on" else ""]
  when able $ set (commandsOn app)  -- without a sandbox it says why instead
    [ #tooltipText := if enabled
        then "Commands are on for this chat. They run in a sandbox, and you are asked first."
        else "Let this chat run commands, in a sandbox" ]
  writeIORef (showing app) False

chooseFolder :: App -> IO ()
chooseFolder app = do
  dialog <- Gtk.fileChooserNativeNew (Just "Choose a folder to attach (read-only until you say otherwise)")
    (Just (window app)) Gtk.FileChooserActionSelectFolder (Just "Attach") (Just "Cancel")
  answer <- Gtk.nativeDialogRun dialog
  chosen <- if answer == fromIntegral (fromEnum Gtk.ResponseTypeAccept)
              then Gtk.fileChooserGetFilename dialog else pure Nothing
  Gtk.nativeDialogDestroy dialog
  forM_ chosen $ checkFolder >=> \case
    Left why -> #setText (status app) why
    Right real -> do
      c <- readIORef (current app)
      unless (real `elem` map attachedPath (chatFolders c)) $
        setFolders app (chatFolders c ++ [Attached real False])

toggleWrite :: App -> Attached -> IO ()
toggleWrite app a = do
  c <- readIORef (current app)
  let change = setFolders app [ if x == a then x { writable = not (writable x) } else x | x <- chatFolders c ]
  if writable a then change else case checkWritable (attachedPath a) of
    Left why -> #setText (status app) why
    Right () -> change

-- | Change this chat's folders. When one is taken away, whatever the model got
-- from folders is taken out of what it is sent from now on.
setFolders :: App -> [Attached] -> IO ()
setFolders app new' = do
  c <- readIORef (current app)
  let gone = any (\a -> attachedPath a `notElem` map attachedPath new') (chatFolders c)
      history = if gone then forgetSummary (forgetFolder (chatHistory c)) else chatHistory c
  changeChat app c { chatFolders = new', chatHistory = history }

setCommands :: App -> Bool -> IO ()
setCommands app yes = do
  c <- readIORef (current app)
  changeChat app c { chatCommands = yes }

changeChat :: App -> Chat -> IO ()
changeChat app changed = do
  running <- readIORef (worker app)
  when (isNothing running) $ do
    -- what you allowed was for the chat as it was
    granted app (chatId changed) >>= \allowed' -> writeIORef allowed' []
    writeIORef (measured app) ("", 0)  -- the server's count no longer applies
    #setText (status app) ""
    -- a chat with nothing in it yet is saved along with its first message
    if null (chatLog changed) then writeIORef (current app) changed else commit app changed
    ui $ showChips app >> checkContext app
    #grabFocus (input app)

-- | What this chat has been allowed to do without asking again. Forgotten when
-- Hermit closes.
granted :: App -> Text -> IO (IORef [Text])
granted app ident = readIORef (grants app) >>= \known -> case lookup ident known of
  Just found -> pure found
  Nothing -> do
    fresh <- newIORef []
    modifyIORef (grants app) ((ident, fresh) :)
    pure fresh

chooseTools :: App -> IO ()
chooseTools app = do
  chosen <- maybe [] readModes <$> loadSetting "tools"
  dir <- configDir
  let note = "Web tools always ask. Commands and changes to files are only offered in chats where you "
        <> "switch them on. Skills are read from " <> T.pack (dir </> "skills") <> "."
        <> (if isJust (boxed app) then "" else " Commands need bubblewrap, which isn't working here.")
  toolSettings (window app) chosen note >>= mapM_ (\new' -> do
    saveSetting "tools" (writeModes new')
    writeIORef (warmed app) ("", UTCTime (toEnum 0) 0)  -- the tools sent ahead have changed
    writeIORef (measured app) ("", 0)  -- and the server's count included them
    -- a tool you now want asked about is asked about, whatever was allowed before
    readIORef (grants app) >>= mapM_ (\(_, allowed') -> writeIORef allowed' []))
