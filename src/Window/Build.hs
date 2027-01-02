{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Laying the window out and connecting its buttons and keys.
module Window.Build (build) where

import Control.Concurrent
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Time
import Data.Int (Int32)
import qualified Data.Text as T
import Data.Maybe (fromMaybe, isJust, isNothing)
import System.Directory (findExecutable)
import System.Info (os)
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk

import Attach
import Gauge
import Net (newLocal, newWeb)
import Sandbox
import Settings
import Sizing
import Speech
import Store
import Theme
import Vault
import Widgets

import Window.Access
import Window.Composer
import Window.Conversation
import Window.Models
import Window.Reply
import Window.Sidebar
import Window.State
import Window.Themes
import Window.Usage
import Window.Voice

-- | Widest the conversation gets, in pixels.
columnWidth :: Int32
columnWidth = 760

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
  unless (os == "mingw32") $ do  -- commands are Linux only
    when (isNothing sandboxHere) $ do  -- greyed out, saying why
      installed <- isJust <$> findExecutable "bwrap"
      set run
        [ #sensitive := False
        , #tooltipText := if installed
            then "Commands are off: the sandbox (bubblewrap) couldn't start. On Ubuntu this is usually AppArmor; see Commands in Hermit's README."
            else "Commands need bubblewrap. Install it with \"sudo apt install bubblewrap\", then restart Hermit." ]
    #show runIcon >> #show run
  #packStart actions run False False 0
  attached <- vbox 4
  set attached [#halign := Gtk.AlignStart]
  #packStart composer overlay False False 0
  #packStart composer actions False False 0
  #packStart bottom info False False 0
  #packStart bottom attached False False 0

  -- a message waiting for the reply to finish
  waiting <- hbox 6
  set waiting [#noShowAll := True]
  waitingText <- label ""
  set waitingText [#ellipsize := toEnum 3, #maxWidthChars := 50, #singleLineMode := True]
  nowButton <- new Gtk.Button
    [#label := "Send now", #tooltipText := "Send it now: after a running tool finishes, or else by stopping the reply"]
  editQueued <- iconButton "document-edit-symbolic" "Put it back in the message box"
  dropQueued <- iconButton "window-close-symbolic" "Don't send it"
  styled "folderchip" waiting
  set waiting [#halign := Gtk.AlignStart]
  #packStart waiting waitingText False False 0
  forM_ [nowButton, editQueued, dropQueued] $ \w -> #packStart waiting w False False 0
  forM_ [Gtk.toWidget waitingText, Gtk.toWidget nowButton, Gtk.toWidget editQueued, Gtk.toWidget dropQueued] $ \w ->
    w >>= #show
  #packStart bottom waiting False False 0
  held <- newIORef Nothing
  inHurry <- newIORef False
  stepping <- newIORef False
  let showHeld = readIORef held >>= \case
        Nothing -> #hide waiting
        Just t -> do
          asked <- readIORef inHurry
          #setText waitingText ((if asked then "After this tool: " else "Next: ") <> T.unwords (T.words t))
          #show waiting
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
           <*> pure aloud <*> newIORef Nothing <*> newIORef (pure ()) <*> newIORef ("", UTCTime (toEnum 0) 0)
           <*> pure (Queue held inHurry stepping showHeld) <*> newIORef []
  writeIORef (relister app) (refreshList app)

  themePicker themer themeBox win (#setText info)

  -- events
  _ <- on win #destroy $ do
         silence app
         -- a reply cut short like this isn't in the history, so the chat says so
         running <- readIORef (worker app)
         when (isJust running) $ modifyIORef (pending app)
           (Note "Closed before the reply finished. The model won't remember this exchange." :)
         finish app
         Gtk.mainQuit
  _ <- on talkButton #clicked $ talk app
  _ <- on aloud #toggled $ do
         yes <- get aloud #active
         saveSetting "readaloud" (if yes then "on" else "off")
         unless yes $ hush app
  _ <- on spokenBox #changed $ #getActiveId spokenBox >>= mapM_ (saveSetting "speechlanguage")
  _ <- on hideBar #clicked $ #hide aside >> #show reveal
  _ <- on reveal #clicked $ #show aside >> #hide reveal
  _ <- on fresh #clicked $ startNew app
  _ <- on nowButton #clicked $ hurry app
  _ <- on editQueued #clicked $ unhold app True
  _ <- on dropQueued #clicked $ unhold app False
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
         warm app
  _ <- on go #clicked $ readIORef (worker app) >>= \case
         Just _ -> stop app
         Nothing -> submit app
  _ <- on text #keyPressEvent $ \event -> do
         pressed <- get event #keyval
         mods <- get event #state
         if pressed `elem` [Gdk.KEY_Return, Gdk.KEY_KP_Enter] && Gdk.ModifierTypeShiftMask `notElem` mods
           then do
             composing <- #imContextFilterKeypress text event
             unless composing $ readIORef (worker app) >>= \running ->
               if isNothing running then submit app else hold app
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
    Gdk.KEY_n | control && shift -> done $ when (isNothing running) (startTemporary app)
    Gdk.KEY_n | ctrl -> done $ when (isNothing running) (startNew app)
    Gdk.KEY_k | ctrl -> done $ showBar app True >> #grabFocus (search app)
    Gdk.KEY_b | ctrl -> done $ get (sidebar app) #visible >>= showBar app . not
    k | control, k `elem` [Gdk.KEY_plus, Gdk.KEY_equal, Gdk.KEY_KP_Add] -> done $ textSize app 1
      | control, k `elem` [Gdk.KEY_minus, Gdk.KEY_underscore, Gdk.KEY_KP_Subtract] -> done $ textSize app (-1)
      | control, k `elem` [Gdk.KEY_0, Gdk.KEY_KP_0] -> done $ textSize app 0
    Gdk.KEY_Escape
      | isJust running -> done $ stop app
      | Listening _ <- spoken -> done $ forget app
      | isJust reading -> done $ hush app
      | isJust edit -> done $ cancelEdit app
    _ -> pure False

showBar :: App -> Bool -> IO ()
showBar app yes = do
  set (sidebar app) [#visible := yes]
  set (showSidebar app) [#visible := not yes]

stop :: App -> IO ()
stop app = do
  writeIORef (hurried (queue app)) False  -- a plain stop sends nothing
  readIORef (worker app) >>= mapM_ (forkIO . killThread)  -- killThread can block, so not on the GTK thread
