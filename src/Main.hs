{-# LANGUAGE CPP, LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Hermit: a small chat window for models served on this computer.
-- The layout follows Open WebUI: saved chats on the left, conversation on the right.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Int (Int32)
import Data.List (elemIndex, sortOn, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk
import Network.HTTP.Client (Manager)
import System.Directory (getHomeDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.Exit (die)
import Text.Read (readMaybe)
#ifdef mingw32_HOST_OS
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
#endif

import Agent
import Attach
import Context
import Export
import Names (modelTitle)
import Folder (Attached (..), checkFolder, checkWritable, forgetFolder)
import Gauge
import Net
  ( Reasoning, contextLength, listModels, modelFolder, newLocal, newWeb, reasoningFields, reasoningLevels
  , searchAvailable )
import Sandbox
import Settings
import Sizing
import Skills
import Speakable
import Speech
import Store
import Theme
import Think
import Tools
import qualified Transcript as View
import Transcript (ReplyView (..), smallButton)
import Vault
import Widgets

-- Ollama, LM Studio, then llama-server. Pass a port on the command line to use
-- only that one.
defaultPorts :: [Int]
defaultPorts = [11434, 1234, 8080]

-- | Widest the conversation gets, in pixels.
columnWidth :: Int32
columnWidth = 760

data App = App
  { window :: Gtk.Window
  -- sidebar
  , sidebar :: Gtk.Box
  , showSidebar :: Gtk.Button
  , newButton :: Gtk.Button
  , search :: Gtk.SearchEntry
  , chatList :: Gtk.ListBox
  , rows :: IORef [Maybe Text]        -- chat id of each list row; Nothing for headings
  -- conversation
  , temporaryMark :: Gtk.Label
  , picker :: Gtk.ComboBoxText
  , welcomeTop, welcomeBottom :: Gtk.Box
  , welcome :: Gtk.Label
  , scroller :: Gtk.ScrolledWindow
  , column :: Gtk.Box
  , stick :: IORef Bool               -- keep scrolled to the newest text
  , status :: Gtk.Label
  , input :: Gtk.TextView
  , send :: Gtk.Button
  -- state, only touched on the GTK thread
  , models :: IORef [(Int, Text)]     -- (port, model), same order as the picker
  , chats :: IORef [Chat]             -- saved chats
  , current :: IORef Chat
  , pending :: IORef [Entry]          -- the reply being written, newest first
  , live :: IORef (Maybe Live)        -- where it is written
  , userRow, replyRow :: IORef (Maybe Gtk.Box)  -- under your last message and its reply
  , offered :: IORef [IO ()]          -- removes the retry and edit buttons now shown
  , editing :: IORef (Maybe Text)     -- while editing: what was in the box before
  , picking :: IORef Bool             -- the program, not you, is changing the model
  , contexts :: IORef [((Int, Text), Int)]  -- context length each model last ran with
  , measured :: IORef (Text, Int)     -- chat id and its size by the server's count
  , gauge :: Maybe Double -> Text -> IO ()  -- how full the context is
  , vault :: Key                     -- encrypts the saved chats
  , worker :: IORef (Maybe ThreadId)
  , local, web :: Manager
  , textSize :: Int -> IO ()         -- larger (1), smaller (-1), normal (0)
  , folder :: Gtk.Label              -- where the chosen model is stored
  , effort :: Gtk.ComboBoxText       -- how hard it thinks, if it has levels
  , efforts :: IORef (Maybe ((Int, Text), Reasoning))  -- whose levels those are
  , chips :: Gtk.Box                 -- the folders attached to this chat
  , attach :: Gtk.Button
  -- tools
  , boxed :: Maybe Sandbox           -- if commands can be run safely here
  , commandsOn :: Gtk.ToggleButton
  , showing :: IORef Bool            -- the program, not you, is setting that button
  , grants :: IORef [(Text, IORef [Text])]  -- what each chat has been allowed
  -- speech
  , speech :: Speech
  , mic :: Gtk.Button
  , hearing :: IORef Hearing
  , talking :: IORef (Maybe (IORef Text, ThreadId, IO ()))  -- what is being read, and how to tidy up
  , readReplies :: Gtk.CheckButton
  , newest :: IORef (Maybe (Gtk.Button, IORef Text))     -- the last reply's "read aloud"
  }

-- | Where a spoken message is.
data Hearing = Silent | Listening Recording | Writing ThreadId (MVar ())

-- | A reply while it streams in.
data Live = Live
  { liveView :: ReplyView
  , liveShown :: Gtk.Label        -- the answer as typed so far
  , liveSource :: IORef Text      -- the answer, for the copy button
  , liveRaw :: IORef Text         -- content as received, may hold <think> tags
  , liveReasoning :: IORef Text   -- thinking sent separately
  }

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

---------------------------------------------------------------- building

hbox, vbox :: Int32 -> IO Gtk.Box
hbox n = new Gtk.Box [#orientation := Gtk.OrientationHorizontal, #spacing := n]
vbox n = new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := n]

build :: Themer -> Key -> [Chat] -> IO App
build themer key savedChats = do
  win <- new Gtk.Window [#title := "Hermit"]
  rememberSize win
  whole <- hbox 0
  #add win whole

  -- sidebar
  aside <- vbox 6
  set aside [#name := "sidebar", #widthRequest := 250]
  header <- hbox 4
  brand <- new Gtk.Label [#label := "Hermit", #name := "brand", #xalign := 0, #marginStart := 8]
  hideBar <- iconButton "open-menu-symbolic" "Hide sidebar"
  #packStart header brand True True 0
  #packStart header hideBar False False 0
  fresh <- iconButton "document-new-symbolic" "New chat (Ctrl+N). Ctrl+Shift+N: temporary chat, not saved"
  set fresh [#name := "newchat", #label := "New Chat", #xalign := 0]
  find <- new Gtk.SearchEntry [#placeholderText := "Search"]
  listScroll <- new Gtk.ScrolledWindow [#hscrollbarPolicy := Gtk.PolicyTypeNever]
  list <- new Gtk.ListBox []
  #add listScroll list
  themeBox <- new Gtk.ComboBoxText [#tooltipText := "Theme"]
  #packStart aside header False False 0
  #packStart aside fresh False False 0
  #packStart aside find False False 0
  #packStart aside listScroll True True 0
  -- speech, if packaging/speech.sh has been run
  spk <- findSpeech
  let canTalk = not (null (voices spk)) && isJust (player spk)
      canHear = isJust (listener spk) && isJust (recorder spk)
  aloud <- new Gtk.CheckButton [#label := "Read replies aloud", #marginStart := 8]
  when canTalk $ do
    loadSetting "readaloud" >>= \v -> set aloud [#active := v == Just "on"]
    #packStart aside aloud False False 0
  spokenBox <- new Gtk.ComboBoxText [#tooltipText := "The language you speak. Naming it is about twice as fast."]
  when canHear $ do
    forM_ [("any", "I speak: any language"), ("en", "I speak: English"), ("pt", "I speak: Português")] $
      \(ident, name) -> #append spokenBox (Just ident) name
    chosen <- loadSetting "speechlanguage"
    _ <- #setActiveId spokenBox (Just (fromMaybe "any" chosen))
    #packStart aside spokenBox False False 0
  toolsButton <- new Gtk.Button [#label := "Tools\8230"]
  styled "flat" toolsButton
  #packStart aside toolsButton False False 0
  #packStart aside themeBox False False 0
  #packStart whole aside False False 0

  -- conversation
  main' <- vbox 0
  #packStart whole main' True True 0

  top <- hbox 4
  set top [#name := "top", #margin := 6]
  reveal <- iconButton "open-menu-symbolic" "Show sidebar"
  combo <- new Gtk.ComboBoxText []
  #packStart top reveal False False 0
  #packStart top combo False False 0
  levels <- new Gtk.ComboBoxText
    [#tooltipText := "How long the model thinks before it answers", #noShowAll := True]
  #packStart top levels False False 0
  stored <- new Gtk.Label [#name := "location", #xalign := 0, #ellipsize := toEnum 2]
  #packStart top stored True True 4
  mark <- new Gtk.Label [#label := "Temporary chat · not saved", #noShowAll := True]
  styled "note" mark
  #packEnd top mark False False 8
  #packStart main' top False False 0

  above <- vbox 0
  title <- new Gtk.Label
    [#name := "welcome", #valign := Gtk.AlignEnd, #vexpand := True, #marginBottom := 18, #wrap := True]
  #packStart above title True True 0
  #packStart main' above True True 0

  scroll <- new Gtk.ScrolledWindow [#hscrollbarPolicy := Gtk.PolicyTypeNever]
  messages <- vbox 18
  set messages [#marginTop := 8, #marginBottom := 16, #valign := Gtk.AlignStart]
  #add scroll messages
  #packStart main' scroll True True 0

  bottom <- vbox 4
  info <- new Gtk.Label [#name := "status", #xalign := 0, #marginStart := 16, #wrap := True]
  composer <- vbox 2
  set composer [#name := "composer"]
  overlay <- new Gtk.Overlay []
  typing <- new Gtk.ScrolledWindow
    [ #hscrollbarPolicy := Gtk.PolicyTypeNever, #propagateNaturalHeight := True
    , #maxContentHeight := 180, #minContentHeight := 24 ]
  text <- new Gtk.TextView [#wrapMode := Gtk.WrapModeWordChar, #acceptsTab := False]
  #add typing text
  #add overlay typing
  hint <- new Gtk.Label
    [#label := "How can I help you today?", #name := "placeholder", #halign := Gtk.AlignStart, #valign := Gtk.AlignStart]
  #addOverlay overlay hint
  #setOverlayPassThrough overlay hint True
  actions <- hbox 0
  go <- iconButton "go-up-symbolic" "Send (Enter)"
  set go [#name := "send"]
  #packEnd actions go False False 0
  talkButton <- iconButton "audio-input-microphone-symbolic" "Speak your message"
  when canHear $ #packEnd actions talkButton False False 0
  (ring, showLevel) <- newGauge
  #packEnd actions ring False False 0
  give <- iconButton "folder-open-symbolic" "Attach a folder to this chat"
  #packStart actions give False False 0
  run <- new Gtk.ToggleButton [#noShowAll := True]
  runIcon <- new Gtk.Image [#iconName := "utilities-terminal-symbolic"]
  set run [#image := runIcon, #alwaysShowImage := True]
  styled "flat" run
  sandboxHere <- findSandbox
  when (isJust sandboxHere) $ #show runIcon >> #show run
  #packStart actions run False False 0
  attached <- vbox 4
  set attached [#halign := Gtk.AlignStart]
  #packStart composer overlay False False 0
  #packStart composer actions False False 0
  #packStart bottom info False False 0
  #packStart bottom attached False False 0
  #packStart bottom composer False False 0
  set bottom [#marginBottom := 14]
  #packStart main' bottom False False 0

  below <- vbox 0
  #packStart main' below True True 0

  -- keep the conversation a readable width and centred
  margin <- newIORef (-1)
  _ <- on main' #sizeAllocate $ \area -> do
    width <- get area #width
    let side = max 20 ((width - columnWidth) `div` 2)
    old <- readIORef margin
    when (side /= old) $ do
      writeIORef margin side
      ui $ forM_ [messages, bottom] $ \w -> set w [#marginStart := side, #marginEnd := side]

  -- The message box grows with its text, but GTK can leave it scrolled as if it
  -- were still small (a dropped file does this). Never scroll past the end.
  inner <- #getVadjustment typing
  let clamp = do
        value <- get inner #value
        upper <- get inner #upper
        page <- get inner #pageSize
        height <- fromIntegral <$> #getAllocatedHeight text
        let end = max 0 (upper - max page height)
        when (value > end) $ set inner [#value := end]
  _ <- on inner #changed $ ui clamp
  _ <- on inner #valueChanged $ ui clamp

  -- follow new text unless you have scrolled up
  atBottom <- newIORef True
  adj <- #getVadjustment scroll
  let lowest = (-) <$> get adj #upper <*> get adj #pageSize
  _ <- on adj #valueChanged $ do
         value <- get adj #value
         end <- lowest
         writeIORef atBottom (value >= end - 20)
  _ <- on adj #changed $ readIORef atBottom >>= \yes ->
         when yes (lowest >>= \y -> set adj [#value := y])

  app <- App win aside reveal fresh find list <$> newIORef []
           <*> pure mark <*> pure combo <*> pure above <*> pure below <*> pure title
           <*> pure scroll <*> pure messages <*> pure atBottom <*> pure info <*> pure text <*> pure go
           <*> newIORef []
           <*> newIORef savedChats
           <*> (newChat >>= newIORef)
           <*> newIORef [] <*> newIORef Nothing
           <*> newIORef Nothing <*> newIORef Nothing <*> newIORef [] <*> newIORef Nothing
           <*> newIORef False
           <*> newIORef [] <*> newIORef ("", 0) <*> pure showLevel
           <*> pure key <*> newIORef Nothing
           <*> newLocal <*> newWeb <*> newTextSizer <*> pure stored
           <*> pure levels <*> newIORef Nothing
           <*> pure attached <*> pure give
           <*> pure sandboxHere <*> pure run <*> newIORef False <*> newIORef []
           <*> pure spk <*> pure talkButton <*> newIORef Silent <*> newIORef Nothing
           <*> pure aloud <*> newIORef Nothing

  themePicker themer themeBox win (#setText info)

  -- events
  _ <- on win #destroy $ silence app >> finish app >> Gtk.mainQuit
  _ <- on talkButton #clicked $ talk app
  _ <- on aloud #toggled $ do
         yes <- get aloud #active
         saveSetting "readaloud" (if yes then "on" else "off")
         unless yes $ hush app
  _ <- on spokenBox #changed $ #getActiveId spokenBox >>= mapM_ (saveSetting "speechlanguage")
  _ <- on hideBar #clicked $ #hide aside >> #show reveal
  _ <- on reveal #clicked $ #show aside >> #hide reveal
  _ <- on fresh #clicked $ startNew app
  _ <- on give #clicked $ chooseFolder app
  _ <- on run #toggled $ do
         byProgram <- readIORef (showing app)
         unless byProgram $ get run #active >>= setCommands app
  _ <- on toolsButton #clicked $ chooseTools app
  _ <- on find #searchChanged $ refreshList app
  _ <- on list #rowActivated $ \row -> do
         n <- #getIndex row
         ids <- readIORef (rows app)
         forM_ (ids !! fromIntegral n) (openChat app)
  _ <- on levels #changed $ do
         byProgram <- readIORef (picking app)
         unless byProgram $ #getActiveId levels >>= mapM_ (saveSetting "reasoning")
  _ <- on combo #changed $ do
         showWelcome app
         showFolder app
         showLevels app
         checkContext app
         byProgram <- readIORef (picking app)
         unless byProgram $ selected app >>= mapM_ (saveSetting "model" . snd)
  buffer <- #getBuffer text
  _ <- on buffer #changed $ do
         #getCharCount buffer >>= \n -> set hint [#visible := n == 0]
         checkContext app
  _ <- on go #clicked $ readIORef (worker app) >>= \running -> case running of
         Just _ -> stop app
         Nothing -> submit app
  _ <- on text #keyPressEvent $ \event -> do
         pressed <- get event #keyval
         mods <- get event #state
         if pressed `elem` [Gdk.KEY_Return, Gdk.KEY_KP_Enter] && Gdk.ModifierTypeShiftMask `notElem` mods
           then do
             composing <- #imContextFilterKeypress text event
             unless composing $ readIORef (worker app) >>= \running ->
               when (running == Nothing) (submit app)
             pure True
           else pure False
  _ <- on win #keyPressEvent $ shortcut app
  acceptFileDrops text main' (#setText info) (checkContext app)
  pure app

-- | Ctrl+N new chat (with Shift, a temporary one), Ctrl+K search, Ctrl+B sidebar,
-- Ctrl+plus, minus and 0 text size, Esc stop or cancel.
shortcut :: App -> Gdk.EventKey -> IO Bool
shortcut app event = do
  pressed <- get event #keyval >>= Gdk.keyvalToLower
  mods <- get event #state
  running <- readIORef (worker app)
  edit <- readIORef (editing app)
  reading <- readIORef (talking app)
  spoken <- readIORef (hearing app)
  let control = Gdk.ModifierTypeControlMask `elem` mods
                && Gdk.ModifierTypeMod1Mask `notElem` mods
      shift = Gdk.ModifierTypeShiftMask `elem` mods
      ctrl = control && not shift
      done act = act >> pure True
  case pressed of
    Gdk.KEY_n | control && shift -> done $ when (running == Nothing) (startTemporary app)
    Gdk.KEY_n | ctrl -> done $ when (running == Nothing) (startNew app)
    Gdk.KEY_k | ctrl -> done $ showBar app True >> #grabFocus (search app)
    Gdk.KEY_b | ctrl -> done $ get (sidebar app) #visible >>= showBar app . not
    k | control, k `elem` [Gdk.KEY_plus, Gdk.KEY_equal, Gdk.KEY_KP_Add] -> done $ textSize app 1
      | control, k `elem` [Gdk.KEY_minus, Gdk.KEY_underscore, Gdk.KEY_KP_Subtract] -> done $ textSize app (-1)
      | control, k `elem` [Gdk.KEY_0, Gdk.KEY_KP_0] -> done $ textSize app 0
    Gdk.KEY_Escape
      | running /= Nothing -> done $ stop app
      | Listening _ <- spoken -> done $ forget app
      | isJust reading -> done $ hush app
      | edit /= Nothing -> done $ cancelEdit app
    _ -> pure False

showBar :: App -> Bool -> IO ()
showBar app yes = do
  set (sidebar app) [#visible := yes]
  set (showSidebar app) [#visible := not yes]

stop :: App -> IO ()
stop app = readIORef (worker app) >>= mapM_ (\t ->
  void (forkIO (killThread t)))  -- killThread can block, so not on the GTK thread

-- | "a", or "a, b or c".
oneOf :: [Text] -> Text
oneOf [] = ""
oneOf [a] = a
oneOf as = T.intercalate ", " (init as) <> " or " <> last as

-- | Look for a model server, and keep looking until one answers.
discover :: App -> [Int] -> IO ()
discover app ports = look False
  where
    look told = do
      found <- concat <$> forM ports (\p -> map ((,) p) <$> listModels (local app) p)
      if null found
        then do
          unless told $ ui $ #setText (status app) $
            "Waiting for a model server on 127.0.0.1, port "
            <> oneOf (map (T.pack . show) ports)
            <> ". Start Ollama, LM Studio or llama-server."
          threadDelay 3000000
          look True
        else ui $ do
          when told $ #setText (status app) ""
          remembered <- loadSetting "model"
          writeIORef (models app) found
          writeIORef (picking app) True
          title <- titles app
          forM_ found $ \(_, m) -> #appendText (picker app) (title m)
          writeIORef (picking app) False
          pickModel app (fromMaybe 0 (remembered >>= (`elemIndex` map snd found)))
          selectModelOf app =<< readIORef (current app)
          showWelcome app

pickModel :: App -> Int -> IO ()
pickModel app i = do
  writeIORef (picking app) True
  #setActive (picker app) (fromIntegral i)
  writeIORef (picking app) False

selected :: App -> IO (Maybe (Int, Text))
selected app = do
  i <- #getActive (picker app)
  found <- readIORef (models app)
  pure $ if i >= 0 && fromIntegral i < length found then Just (found !! fromIntegral i) else Nothing

showWelcome :: App -> IO ()
showWelcome app = do
  chosen <- selected app
  title <- titles app
  #setText (welcome app) (maybe "Hermit" (title . snd) chosen)
  -- the full name stays a hover away
  #setTooltipText (picker app) (snd <$> chosen)

-- | What to call each model, given the ones on offer now.
titles :: App -> IO (Text -> Text)
titles app = modelTitle . map snd <$> readIORef (models app)

-- | Offer the chosen model's reasoning levels, if it has any. Your last choice
-- is kept for every model that has it.
showLevels :: App -> IO ()
showLevels app = do
  chosen <- selected app
  writeIORef (efforts app) Nothing
  #hide (effort app)
  forM_ chosen $ \(port, model) -> forkIO $ do
    found <- reasoningLevels (local app) port model
    forM_ found $ \(how, names, usual) -> ui $ do
      now <- selected app
      when (now == chosen) $ do
        saved <- loadSetting "reasoning"
        writeIORef (picking app) True
        #removeAll (effort app)
        forM_ names $ \n -> #append (effort app) (Just n) ("Reasoning: " <> n)
        _ <- #setActiveId (effort app) (Just (maybe usual (\s -> if s `elem` names then s else usual) saved))
        writeIORef (picking app) False
        writeIORef (efforts app) (Just ((port, model), how))
        #show (effort app)

-- | Say beside the model's name where the server keeps it.
showFolder :: App -> IO ()
showFolder app = do
  chosen <- selected app
  #setText (folder app) ""
  #setTooltipText (folder app) Nothing
  forM_ chosen $ \(port, model) -> forkIO $ do
    found <- modelFolder (local app) port model
    home <- T.pack <$> getHomeDirectory
    forM_ found $ \path -> ui $ do
      now <- selected app
      when (now == chosen) $ do  -- you may have picked another meanwhile
        let short = case T.stripPrefix home path of
              Just rest | T.take 1 rest `elem` ["/", "\\"] -> "~" <> rest
              _ -> path
        #setText (folder app) (T.filter (/= '\0') short)
        #setTooltipText (folder app) (Just ("Stored in " <> T.filter (/= '\0') path))

---------------------------------------------------------------- folders and tools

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
  set (commandsOn app)
    [ #active := chatCommands c
    , #label := if chatCommands c then "Commands on" else ""
    , #tooltipText := if chatCommands c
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
  forM_ chosen $ \path -> checkFolder path >>= \checked -> case checked of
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
  let gone = any (`notElem` map attachedPath new') (map attachedPath (chatFolders c))
      history = if gone then forgetFolder (chatHistory c) else chatHistory c
  changeChat app c { chatFolders = new', chatHistory = history }

setCommands :: App -> Bool -> IO ()
setCommands app yes = do
  c <- readIORef (current app)
  changeChat app c { chatCommands = yes }

changeChat :: App -> Chat -> IO ()
changeChat app changed = do
  running <- readIORef (worker app)
  when (running == Nothing) $ do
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
    -- a tool you now want asked about is asked about, whatever was allowed before
    readIORef (grants app) >>= mapM_ (\(_, allowed') -> writeIORef allowed' []))

-- | Fill the theme list, apply the saved one, and let a file be added.
themePicker :: Themer -> Gtk.ComboBoxText -> Gtk.Window -> (Text -> IO ()) -> IO ()
themePicker themer box win say = do
  shown <- loadTheme >>= newIORef
  let addItem = "Add custom\8230"
      fill wanted = do
        names <- themeNames themer
        let index = fromMaybe 0 (elemIndex wanted names)
        #removeAll box
        forM_ (names ++ [addItem]) (#appendText box)
        #setActive box (fromIntegral index)
      pick = do
        dialog <- Gtk.fileChooserNativeNew (Just "Add a theme from a JSON file")
          (Just win) Gtk.FileChooserActionOpen (Just "Add") (Just "Cancel")
        filter' <- new Gtk.FileFilter []
        #setName filter' (Just "Theme files (JSON)")
        forM_ ["*.json", "*.jsonc"] (#addPattern filter')
        #addFilter dialog filter'
        answer <- Gtk.nativeDialogRun dialog
        chosen <- if answer == fromIntegral (fromEnum Gtk.ResponseTypeAccept)
                    then Gtk.fileChooserGetFilename dialog else pure Nothing
        Gtk.nativeDialogDestroy dialog
        previous <- readIORef shown
        case chosen of
          Nothing -> fill previous
          Just path -> addTheme themer path >>= \result -> case result of
            Left problem -> say ("That theme wasn't added: " <> problem <> ".") >> fill previous
            Right name -> say "" >> fill name
  _ <- on box #changed $ #getActiveText box >>= mapM_ (\name ->
         if name == addItem then pick else do
           writeIORef shown name
           applyTheme themer name
           saveTheme name)
  readIORef shown >>= fill

---------------------------------------------------------------- speech

icon :: Gtk.Button -> Text -> Text -> IO ()
icon button name tip = do
  image <- new Gtk.Image [#iconName := name]
  set button [#image := image, #tooltipText := tip]

-- | The microphone button: start listening, or write down what was said.
talk :: App -> IO ()
talk app = readIORef (hearing app) >>= \case
  Silent -> do
    hush app
    record (speech app) (ui (writeDown app)) >>= \case
      Nothing -> #setText (status app) "The microphone can't be used."
      Just recording -> do
        writeIORef (hearing app) (Listening recording)
        icon (mic app) "media-playback-stop-symbolic" "Done speaking (Esc cancels)"
        #setText (status app) "Listening… click the square when you're done."
  Listening _ -> writeDown app
  Writing _ _ -> pure ()

-- | End the recording and put its words in the message box, for you to send.
writeDown :: App -> IO ()
writeDown app = readIORef (hearing app) >>= \case
  Listening recording -> do
    set (mic app) [#sensitive := False]
    #setText (status app) "Writing it down…"
    language <- loadSetting "speechlanguage"
    done <- newEmptyMVar
    let write = finishRecording recording
          >>= maybe (pure Nothing) (fmap Just . transcribe (speech app) language)
    thread <- flip forkFinally (\_ -> putMVar done ()) $ do
      result <- try write
      ui $ do
        writeIORef (hearing app) Silent
        set (mic app) [#sensitive := True]
        icon (mic app) "audio-input-microphone-symbolic" "Speak your message"
        case result of
          Left e -> #setText (status app)
            ("Couldn't write that down: " <> T.take 300 (T.pack (displayException (e :: SomeException))))
          Right Nothing -> #setText (status app) "Nothing was recorded. Check the microphone."
          Right (Just "") -> #setText (status app) "Didn't catch anything."
          Right (Just said) -> do
            #setText (status app) ""
            draft <- T.stripEnd <$> composed app
            setComposed app (if T.null draft then said else draft <> " " <> said)
            #grabFocus (input app)
    writeIORef (hearing app) (Writing thread done)
  _ -> pure ()

-- | Drop a recording without writing it down.
forget :: App -> IO ()
forget app = readIORef (hearing app) >>= \case
  Listening recording -> do
    writeIORef (hearing app) Silent
    _ <- finishRecording recording
    icon (mic app) "audio-input-microphone-symbolic" "Speak your message"
    #setText (status app) ""
  _ -> pure ()

-- | Stop recording and reading as the window closes, without touching it.
silence :: App -> IO ()
silence app = do
  readIORef (talking app) >>= mapM_ (\(_, thread, _) -> killThread thread)
  readIORef (hearing app) >>= \case
    Listening recording -> void (finishRecording recording)
    -- waited for, so that the recording's file is removed
    Writing thread done -> killThread thread >> takeMVar done
    Silent -> pure ()

-- | Stop reading aloud.
hush :: App -> IO ()
hush app = readIORef (talking app) >>= mapM_ (\(_, thread, tidy) -> do
  writeIORef (talking app) Nothing
  _ <- forkIO (killThread thread)  -- can block, so not on the GTK thread
  tidy)

-- | Offer to read a reply, once there is something in it.
offerReading :: App -> ReplyView -> IORef Text -> IO ()
offerReading app view source = do
  text <- readIORef source
  unless (T.null text || null (voices (speech app)) || isNothing (player (speech app))) $ do
    let button = replyRead view
    #show button
    _ <- on button #clicked $ do
      now <- readIORef (talking app)
      case now of
        Just (which, _, _) | which == source -> hush app
        _ -> readOut app button source
    writeIORef (newest app) (Just (button, source))

readOut :: App -> Gtk.Button -> IORef Text -> IO ()
readOut app button source = do
  hush app
  text <- speakable <$> readIORef source
  listening <- readIORef (hearing app) >>= \case
    Listening _ -> pure True
    _ -> pure False
  -- it would be heard by the microphone
  unless (listening || T.null text) $ do
    icon button "media-playback-stop-symbolic" "Stop reading"
    let tidy = icon button "audio-volume-high-symbolic" "Read aloud"
    thread <- forkFinally (readAloud (speech app) text) $ \result -> do
      me <- myThreadId
      ui $ readIORef (talking app) >>= \case
        Just (_, thread, _) | thread == me -> do
          writeIORef (talking app) Nothing
          tidy
          either (\e -> #setText (status app)
            ("Couldn't read it aloud: " <> T.take 300 (T.pack (displayException e)))) pure result
        _ -> pure ()
    writeIORef (talking app) (Just (source, thread, tidy))

---------------------------------------------------------------- sidebar

matches :: Text -> Chat -> Bool
matches query c = any (T.isInfixOf (T.toCaseFold query) . T.toCaseFold) (chatTitle c : map body (chatLog c))
  where body (User t _) = t
        body (Reply _ _ t) = t
        body (Note t) = t

refreshList :: App -> IO ()
refreshList app = do
  query <- T.strip <$> #getText (search app)
  found <- filter (matches query) . sortOn (Down . chatTime) <$> readIORef (chats app)
  open <- chatId <$> readIORef (current app)
  #getChildren (chatList app) >>= mapM_ #destroy
  zone <- getCurrentTimeZone
  today <- localDay . utcToLocalTime zone <$> getCurrentTime
  let group c = case diffDays today (localDay (utcToLocalTime zone (chatTime c))) of
        0 -> "Today"
        1 -> "Yesterday"
        d | d <= 7 -> "Previous 7 days"
        _ -> "Older"
      add _ [] = pure []
      add previous (c : rest) = do
        heading <- if Just (group c) == previous then pure [] else do
          row <- new Gtk.ListBoxRow [#selectable := False, #activatable := False]
          text <- new Gtk.Label [#label := group c, #xalign := 0]
          styled "group" text
          #add row text
          #add (chatList app) row
          pure [Nothing]
        row <- chatRow app c
        #add (chatList app) row
        when (chatId c == open) $ #selectRow (chatList app) (Just row)
        ((heading ++ [Just (chatId c)]) ++) <$> add (Just (group c)) rest
  add (Nothing :: Maybe Text) found >>= writeIORef (rows app)
  #showAll (chatList app)

chatRow :: App -> Chat -> IO Gtk.ListBoxRow
chatRow app c = do
  row <- new Gtk.ListBoxRow []
  styled "chat" row
  line <- hbox 2
  name <- new Gtk.Label [#label := chatTitle c, #xalign := 0, #ellipsize := toEnum 3, #maxWidthChars := 22]
  more <- iconButton "view-more-symbolic" "Rename or delete"
  #packStart line name True True 0
  #packStart line more False False 0
  #add row line
  _ <- on more #clicked $ do
    menu <- new Gtk.Menu []
    rename <- new Gtk.MenuItem [#label := "Rename"]
    export <- new Gtk.MenuItem [#label := "Export…"]
    delete <- new Gtk.MenuItem [#label := "Delete"]
    #append menu rename
    #append menu export
    #append menu delete
    _ <- on rename #activate $ promptText (window app) "Rename chat" (chatTitle c) >>= mapM_ (\new' -> do
           let apply x = if chatId x == chatId c then x { chatTitle = new' } else x
           modifyIORef (chats app) (map apply)
           modifyIORef (current app) apply
           readIORef (chats app) >>= mapM_ (store app) . filter ((== chatId c) . chatId)
           ui (refreshList app))
    _ <- on export #activate $ do
           latest <- filter ((== chatId c) . chatId) <$> readIORef (chats app)
           titles app >>= \title ->
             mapM_ (exportChat (window app) (#setText (status app)) title) (take 1 latest)
    _ <- on delete #activate $ do
           yes <- confirm (window app) ("Delete “" <> chatTitle c <> "”? This can't be undone.") "Delete"
           when yes $ do
             deleteChat (chatId c)
             modifyIORef (chats app) (filter ((/= chatId c) . chatId))
             open <- chatId <$> readIORef (current app)
             if open == chatId c then startNew app else ui (refreshList app)
    _ <- on menu #selectionDone $ #destroy menu
    #attachToWidget menu more Nothing
    #showAll menu
    #popupAtWidget menu more Gdk.GravitySouthWest Gdk.GravityNorthWest Nothing
  pure row

startNew :: App -> IO ()
startNew app = do
  cancelEdit app
  newChat >>= writeIORef (current app)
  ui $ refreshList app >> render app >> checkContext app >> #grabFocus (input app)

-- | A chat that is never saved, and is gone once you leave it.
startTemporary :: App -> IO ()
startTemporary app = do
  cancelEdit app
  c <- newChat
  writeIORef (current app) c { chatTemporary = True }
  ui $ refreshList app >> render app >> checkContext app >> #grabFocus (input app)

openChat :: App -> Text -> IO ()
openChat app ident = do
  found <- filter ((== ident) . chatId) <$> readIORef (chats app)
  forM_ (take 1 found) $ \c -> do
    cancelEdit app
    writeIORef (current app) c
    selectModelOf app c
    render app
    checkContext app
    #grabFocus (input app)

-- | Pick the model a chat was last answered by, if the server still has it.
selectModelOf :: App -> Chat -> IO ()
selectModelOf app c = do
  found <- map snd <$> readIORef (models app)
  case [ m | Reply m _ _ <- reverse (chatLog c) ] of
    (m : _) | Just i <- elemIndex m found -> pickModel app i
    _ -> pure ()

store :: App -> Chat -> IO ()
store app c = saveChat (vault app) c `catch` \e ->
  #setText (status app) ("Couldn't save the chat: " <> T.pack (displayException (e :: IOException)))

---------------------------------------------------------------- conversation

-- | Show the current chat from scratch.
render :: App -> IO ()
render app = do
  hush app
  writeIORef (newest app) Nothing
  c <- readIORef (current app)
  #getChildren (column app) >>= mapM_ #destroy
  writeIORef (userRow app) Nothing
  writeIORef (replyRow app) Nothing
  writeIORef (offered app) []
  let empty = null (chatLog c)
  forM_ [welcomeTop app, welcomeBottom app] $ \w -> set w [#visible := empty]
  set (scroller app) [#visible := not empty]
  set (temporaryMark app) [#visible := chatTemporary c]
  showChips app
  showWelcome app
  writeIORef (stick app) True
  mapM_ (addEntry app) (chatLog c)
  offerActions app

-- | Append one entry to the screen.
addEntry :: App -> Entry -> IO ()
addEntry app entry = case entry of
  User t _ -> do
    View.addUser (column app) t >>= writeIORef (userRow app) . Just
    writeIORef (replyRow app) Nothing
  Reply m thought t -> do
    source <- newIORef t
    title <- titles app
    view <- View.addReply (column app) (title m, m) source
    writeIORef (replyRow app) (Just (replyButtons view))
    View.showThought view True thought
    unless (T.null t) $ View.fill (replyTo app) (replyBody view) t >> #show (replyCopy view)
    offerReading app view source
  Note t -> View.addNote (column app) t

-- | Put "edit" under your last message and "try again" under its reply.
offerActions :: App -> IO ()
offerActions app = do
  withdrawActions app
  c <- readIORef (current app)
  forM_ (rewind c) $ \_ -> do
    edit <- smallButton "document-edit-symbolic" "Edit and send again" (startEdit app)
    again <- smallButton "view-refresh-symbolic" "Try again (replaces this reply)" (retry app)
    under <- readIORef (userRow app)
    forM_ under $ \box -> #packStart box edit False False 0
    place <- readIORef (replyRow app) >>= \found -> case found of
      Just box -> pure box
      Nothing -> do  -- it failed or was stopped before any reply
        box <- hbox 0
        #packStart (column app) box False False 0
        #show box
        modifyIORef (offered app) (#destroy box :)
        pure box
    #packStart place again False False 0
    #show edit
    #show again
    modifyIORef (offered app) ([#destroy edit, #destroy again] ++)

withdrawActions :: App -> IO ()
withdrawActions app = do
  readIORef (offered app) >>= sequence_
  writeIORef (offered app) []

-- | Replace your last message and everything after it with a fresh attempt.
retry :: App -> IO ()
retry app = do
  cancelEdit app
  c <- readIORef (current app)
  running <- readIORef (worker app)
  chosen <- selected app
  case (running, chosen, rewind c) of
    (Nothing, Just (port, model), Just (before, text)) -> do
      writeIORef (current app) before
      render app
      sendMessage app port model before text
    (Nothing, Nothing, _) -> #setText (status app) "No model is available yet."
    _ -> pure ()

composed :: App -> IO Text
composed app = do
  buffer <- #getBuffer (input app)
  (from, to) <- #getBounds buffer
  #getText buffer from to False

setComposed :: App -> Text -> IO ()
setComposed app t = #getBuffer (input app) >>= \buffer -> #setText buffer t (-1)

-- | Put a quotation at the end of the message box, ready to be answered.
replyTo :: App -> Text -> IO ()
replyTo app quote = do
  draft <- T.stripEnd <$> composed app
  setComposed app ((if T.null draft then "" else draft <> "\n\n") <> quote <> "\n\n")
  buffer <- #getBuffer (input app)
  #getInsert buffer >>= #scrollMarkOnscreen (input app)
  #grabFocus (input app)

startEdit :: App -> IO ()
startEdit app = do
  c <- readIORef (current app)
  running <- readIORef (worker app)
  forM_ (rewind c) $ \(_, text) -> when (running == Nothing) $ do
    already <- readIORef (editing app)
    when (already == Nothing) $ composed app >>= writeIORef (editing app) . Just
    setComposed app text
    #setText (status app) "Editing your last message. Enter sends it and replaces what followed; Esc cancels."
    #grabFocus (input app)

-- | Put back whatever was in the message box.
cancelEdit :: App -> IO ()
cancelEdit app = readIORef (editing app) >>= mapM_ (\draft -> do
  writeIORef (editing app) Nothing
  setComposed app draft
  #setText (status app) "")

-- | The reply being streamed, starting one if needed.
liveReply :: App -> Text -> IO Live
liveReply app model = readIORef (live app) >>= \l -> case l of
  Just current' -> pure current'
  Nothing -> do
    modifyIORef (pending app) (Reply model "" "" :)
    source <- newIORef ""
    title <- titles app
    view <- View.addReply (column app) (title model, model) source
    writeIORef (replyRow app) (Just (replyButtons view))
    shown <- label ""
    set shown [#selectable := True]
    #packStart (replyBody view) shown False False 0
    #show shown
    made <- Live view shown source <$> newIORef "" <*> newIORef ""
    writeIORef (live app) (Just made)
    pure made

addText, addThought :: App -> Text -> Text -> IO ()
addText app model piece = do
  l <- liveReply app model
  modifyIORef (liveRaw l) (<> T.filter (/= '\0') piece)
  update app l
addThought app model piece = do
  l <- liveReply app model
  modifyIORef (liveReasoning l) (<> T.filter (/= '\0') piece)
  update app l

-- | Streamed text is shown as typed until the reply ends, then formatted.
update :: App -> Live -> IO ()
update app l = do
  (inline, answer) <- splitThink <$> readIORef (liveRaw l)
  thought <- (<> inline) <$> readIORef (liveReasoning l)
  writeIORef (liveSource l) answer
  View.showThought (liveView l) (not (T.null answer)) thought
  #setText (liveShown l) answer
  unless (T.null answer) $ #show (replyCopy (liveView l))
  modifyIORef (pending app) $ \es -> case es of
    (Reply m _ _ : rest) -> Reply m thought answer : rest
    _ -> es

-- | The reply being streamed is complete: format it.
sealReply :: App -> IO ()
sealReply app = do
  readIORef (live app) >>= mapM_ (\l -> do
    let view = liveView l
    (inline, _) <- splitThink <$> readIORef (liveRaw l)
    thought <- (<> inline) <$> readIORef (liveReasoning l)
    View.showThought view True thought
    answer <- readIORef (liveSource l)
    unless (T.null answer) $ View.fill (replyTo app) (replyBody view) answer
    offerReading app view (liveSource l)
    #destroy (liveShown l))  -- after adding, so the view doesn't jump
  writeIORef (live app) Nothing

addNote :: App -> Text -> IO ()
addNote app s = do
  sealReply app
  modifyIORef (pending app) (Note s :)
  addEntry app (Note s)

-- | Move the pending reply into the chat and save it.
finish :: App -> IO ()
finish app = do
  new' <- reverse <$> atomicModifyIORef' (pending app) (\es -> ([], es))
  unless (null new') $ do
    c <- readIORef (current app)
    commit app c { chatLog = chatLog c ++ new' }

commit :: App -> Chat -> IO ()
commit app c = do
  writeIORef (current app) c
  unless (chatTemporary c) $ do  -- temporary chats stay out of the list too
    modifyIORef (chats app) ((c :) . filter ((/= chatId c) . chatId))
    store app c

busy :: App -> Bool -> IO ()
busy app yes = do
  -- Switching chats mid-reply would put text in the wrong one.
  set (chatList app) [#sensitive := not yes]
  set (newButton app) [#sensitive := not yes]
  set (picker app) [#sensitive := not yes]
  set (effort app) [#sensitive := not yes]
  set (attach app) [#sensitive := not yes]
  set (commandsOn app) [#sensitive := not yes]
  #getChildren (chips app) >>= mapM_ (\row -> set row [#sensitive := not yes])
  image <- new Gtk.Image [#iconName := if yes then "media-playback-stop-symbolic" else "go-up-symbolic"]
  set (send app) [#image := image, #tooltipText := if yes then "Stop (Esc)" else "Send (Enter)"]

submit :: App -> IO ()
submit app = do
  text <- T.strip <$> composed app
  chosen <- selected app
  forM_ chosen $ \(port, model) -> unless (T.null text) $ do
    edit <- readIORef (editing app)
    c <- readIORef (current app)
    case (edit, rewind c) of
      (Just draft, Just (before, previous)) -> do
        writeIORef (editing app) Nothing
        -- a title taken from the old message follows the new one
        let before' = if null (chatLog before) && chatTitle before == titleFrom previous
                        then before { chatTitle = "" } else before
        writeIORef (current app) before'
        render app
        sendMessage app port model before' text
        setComposed app draft
      _ -> do
        sendMessage app port model c text
        setComposed app ""

-- | Fill the ring by how much of the model's context the chat takes, with what
-- is in the message box. Only lengths seen after a reply here are used, since
-- another program may have loaded the model differently. While a reply is
-- coming the ring stays as it was, since the chat is not yet updated.
checkContext :: App -> IO ()
checkContext app = readIORef (worker app) >>= \running -> when (isNothing running) $ do
  chosen <- selected app
  known <- readIORef (contexts app)
  c <- readIORef (current app)
  (ident, counted) <- readIORef (measured app)
  draft <- composed app
  let used = max (estimate (chatHistory c)) (if ident == chatId c then counted else 0)
             + textTokens draft
  case chosen >>= (`lookup` known) of
    Just size -> gauge app (Just (fromIntegral used / fromIntegral size)) (describe size used)
    Nothing -> gauge app Nothing "Context use shows here after a reply, if the server reports its context length."

-- | After a reply, ask what context length the model is running with.
measureContext :: App -> Int -> Text -> IO ()
measureContext app port model = void $ forkIO $
  contextLength (local app) port model >>= mapM_ (\size -> ui $ do
    modifyIORef (contexts app) ((((port, model), size) :) . filter ((/= (port, model)) . fst))
    checkContext app)

-- | Send one message as the next in this chat.
sendMessage :: App -> Int -> Text -> Chat -> Text -> IO ()
sendMessage app port model old text = do
  #setText (status app) ""
  saveSetting "model" model
  withdrawActions app
  hush app
  writeIORef (newest app) Nothing
  writeIORef (stick app) True
  writeIORef (live app) Nothing
  now <- getCurrentTime
  let title = if T.null (chatTitle old) then titleFrom text else chatTitle old
      entry = User text (Just (length (chatHistory old)))
  when (null (chatLog old)) $ do
    forM_ [welcomeTop app, welcomeBottom app] $ \w -> set w [#visible := False]
    set (scroller app) [#visible := True]
  addEntry app entry
  -- save the question straight away, so it survives closing the window
  commit app old { chatTitle = title, chatTime = now, chatLog = chatLog old ++ [entry] }
  refreshList app
  busy app True
  let hooks = Hooks
        { onStatus = ui . #setText (status app)
        , onText = ui . addText app model
        , onThought = ui . addThought app model
        , onNote = ui . addNote app
        , askUser = askTool (window app)
        }
  standing <- maybe "" (T.take 8000) <$> loadSetting "instructions.txt"
  listed <- readIORef (efforts app)
  level <- #getActiveId (effort app)
  let thinking = case (listed, level) of
        (Just (whose, how), Just name) | whose == (port, model) -> reasoningFields how name
        _ -> []
  chosenModes <- maybe [] readModes <$> loadSetting "tools"
  allowedHere <- granted app (chatId old)
  found <- configDir >>= listSkills . (</> "skills")
  searchAt <- (>>= readMaybe . T.unpack) <$> loadSetting "searchport"
  let turn = do
        let searching = fromMaybe 8888 searchAt
        answering <- searchAvailable (local app) searching
        let setup = Setup
              { folders = chatFolders old, commands = chatCommands old, sandbox = boxed app
              , modes = chosenModes, skills = found
              , searchPort = if answering then Just searching else Nothing
              , allowed = allowedHere, instructions = standing }
        runTurn (local app) (web app) hooks port model thinking setup (chatHistory old) text
  t <- forkFinally turn $ \result -> ui $ do
    case result of
      Right (Just (history, prompt)) -> do
        modifyIORef (current app) (\c -> c { chatHistory = history })
        -- the server's count of what it was sent, plus the answer just added
        forM_ prompt $ \n -> writeIORef (measured app)
          (chatId old, n + estimate (drop (length history - 1) history))
      Right Nothing -> pure ()
      Left e | Just ThreadKilled <- fromException e ->
                 addNote app "Stopped. The model won't remember this exchange."
             | otherwise ->
                 addNote app ("Error: " <> T.take 500 (T.pack (displayException e)))
    sealReply app
    finish app
    readIORef (current app) >>= commit app  -- history may have changed
    case result of
      Right (Just _) -> do
        wanted <- get (readReplies app) #active
        silent <- readIORef (hearing app) >>= \case
          Silent -> pure True
          _ -> pure False
        when (wanted && silent) $ readIORef (newest app) >>= mapM_ (uncurry (readOut app))
      _ -> pure ()
    writeIORef (worker app) Nothing
    #setText (status app) ""
    busy app False
    offerActions app
    refreshList app
    checkContext app
    measureContext app port model
  writeIORef (worker app) (Just t)
