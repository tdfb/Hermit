{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}

-- | Hermit: a small chat window for models served on this computer.
-- The layout follows Open WebUI: saved chats on the left, conversation on the right.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Int (Int32)
import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk
import Network.HTTP.Client (Manager)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

import Agent
import Markdown
import Net (listModels, newLocal, newWeb)
import Store
import Theme
import Vault
import Widgets

-- Ollama, then LM Studio. Pass a port on the command line to use another server.
defaultPorts :: [Int]
defaultPorts = [11434, 1234]

-- | Widest the conversation gets, in pixels.
columnWidth :: Int32
columnWidth = 760

data App = App
  { window :: Gtk.Window
  -- sidebar
  , showSidebar :: Gtk.Button
  , newButton :: Gtk.Button
  , search :: Gtk.SearchEntry
  , chatList :: Gtk.ListBox
  , rows :: IORef [Maybe Text]        -- chat id of each list row; Nothing for headings
  -- conversation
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
  , live :: IORef (Maybe (Gtk.Box, Gtk.Label, IORef Text))  -- where it is written
  , vault :: Key                     -- encrypts the saved chats
  , worker :: IORef (Maybe ThreadId)
  , local, web :: Manager
  }

main :: IO ()
main = do
  args <- getArgs
  ports <- case args of
    [] -> pure defaultPorts
    [p] | Just n <- readMaybe p, n > 0, n < 65536 -> pure [n]
    _ -> die "usage: hermit [port]"
  _ <- Gtk.init Nothing
  -- Otherwise a message's whole text gets selected when it takes focus.
  Gtk.settingsGetDefault >>= mapM_ (\s -> set s [#gtkLabelSelectOnFocus := False])
  apply <- newThemer
  loadTheme >>= apply
  openKey >>= \result -> case result of
    Left problem -> alert problem
    Right key -> do
      old <- hasPassphraseVault
      if not old then start ports apply key else
        askOldPassphrase >>= mapM_ (\previous -> do
          rekey previous key
          removePassphraseVault
          start ports apply key)

start :: [Int] -> (Text -> IO ()) -> Key -> IO ()
start ports apply key = do
  (saved, unreadable) <- loadChats key
  app <- build apply key saved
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

build :: (Text -> IO ()) -> Key -> [Chat] -> IO App
build apply key savedChats = do
  win <- new Gtk.Window [#title := "Hermit", #defaultWidth := 1040, #defaultHeight := 680]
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
  fresh <- iconButton "document-new-symbolic" "New chat"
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
  #packStart composer overlay False False 0
  #packStart composer actions False False 0
  #packStart bottom info False False 0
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

  app <- App win reveal fresh find list <$> newIORef []
           <*> pure combo <*> pure above <*> pure below <*> pure title
           <*> pure scroll <*> pure messages <*> pure atBottom <*> pure info <*> pure text <*> pure go
           <*> newIORef []
           <*> newIORef savedChats
           <*> (newChat >>= newIORef)
           <*> newIORef [] <*> newIORef Nothing <*> pure key <*> newIORef Nothing
           <*> newLocal <*> newWeb

  -- theme picker
  saved <- loadTheme
  forM_ themeNames (#appendText themeBox)
  let chosen = fromMaybe 0 (elemIndex saved themeNames)
  #setActive themeBox (fromIntegral chosen)
  apply (themeNames !! chosen)
  _ <- on themeBox #changed $
         #getActiveText themeBox >>= mapM_ (\name -> apply name >> saveTheme name)

  -- events
  _ <- on win #destroy $ finish app >> Gtk.mainQuit
  _ <- on hideBar #clicked $ #hide aside >> #show reveal
  _ <- on reveal #clicked $ #show aside >> #hide reveal
  _ <- on fresh #clicked $ startNew app
  _ <- on find #searchChanged $ refreshList app
  _ <- on list #rowActivated $ \row -> do
         n <- #getIndex row
         ids <- readIORef (rows app)
         forM_ (ids !! fromIntegral n) (openChat app)
  _ <- on combo #changed $ showWelcome app
  buffer <- #getBuffer text
  _ <- on buffer #changed $ #getCharCount buffer >>= \n -> set hint [#visible := n == 0]
  _ <- on go #clicked $ readIORef (worker app) >>= \running -> case running of
         -- killThread can block, so don't do it on the GTK thread.
         Just t -> void (forkIO (killThread t))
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
  pure app

discover :: App -> [Int] -> IO ()
discover app ports = do
  found <- concat <$> forM ports (\p -> map ((,) p) <$> listModels (local app) p)
  ui $ do
    writeIORef (models app) found
    forM_ found $ \(_, m) -> #appendText (picker app) m
    if null found
      then #setText (status app) $
             "No model server answered on 127.0.0.1, port "
             <> T.intercalate " or " (map (T.pack . show) ports)
             <> ". Start Ollama or LM Studio's server, then reopen Hermit."
      else do
        #setActive (picker app) 0
        selectModelOf app =<< readIORef (current app)
    showWelcome app

selected :: App -> IO (Maybe (Int, Text))
selected app = do
  i <- #getActive (picker app)
  found <- readIORef (models app)
  pure $ if i >= 0 && fromIntegral i < length found then Just (found !! fromIntegral i) else Nothing

showWelcome :: App -> IO ()
showWelcome app = selected app >>= \m -> #setText (welcome app) (maybe "Hermit" snd m)

---------------------------------------------------------------- sidebar

matches :: Text -> Chat -> Bool
matches query c = any (T.isInfixOf (T.toCaseFold query) . T.toCaseFold) (chatTitle c : map body (chatLog c))
  where body (User t) = t
        body (Reply _ t) = t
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
    delete <- new Gtk.MenuItem [#label := "Delete"]
    #append menu rename
    #append menu delete
    _ <- on rename #activate $ promptText (window app) "Rename chat" (chatTitle c) >>= mapM_ (\new' -> do
           let apply x = if chatId x == chatId c then x { chatTitle = new' } else x
           modifyIORef (chats app) (map apply)
           modifyIORef (current app) apply
           readIORef (chats app) >>= mapM_ (store app) . filter ((== chatId c) . chatId)
           ui (refreshList app))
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
  newChat >>= writeIORef (current app)
  ui $ refreshList app >> render app >> #grabFocus (input app)

openChat :: App -> Text -> IO ()
openChat app ident = do
  found <- filter ((== ident) . chatId) <$> readIORef (chats app)
  forM_ (take 1 found) $ \c -> do
    writeIORef (current app) c
    selectModelOf app c
    render app
    #grabFocus (input app)

-- | Pick the model a chat was last answered by, if the server still has it.
selectModelOf :: App -> Chat -> IO ()
selectModelOf app c = do
  found <- map snd <$> readIORef (models app)
  case [ m | Reply m _ <- reverse (chatLog c) ] of
    (m : _) | Just i <- elemIndex m found -> #setActive (picker app) (fromIntegral i)
    _ -> pure ()

store :: App -> Chat -> IO ()
store app c = saveChat (vault app) c `catch` \e ->
  #setText (status app) ("Couldn't save the chat: " <> T.pack (displayException (e :: IOException)))

---------------------------------------------------------------- conversation

-- | Show the current chat from scratch.
render :: App -> IO ()
render app = do
  c <- readIORef (current app)
  #getChildren (column app) >>= mapM_ #destroy
  let empty = null (chatLog c)
  forM_ [welcomeTop app, welcomeBottom app] $ \w -> set w [#visible := empty]
  set (scroller app) [#visible := not empty]
  showWelcome app
  writeIORef (stick app) True
  mapM_ (addEntry app) (chatLog c)

-- | Append one entry to the screen.
addEntry :: App -> Entry -> IO ()
addEntry app entry = do
  case entry of
    User t -> do
      l <- label t
      set l [#selectable := True, #halign := Gtk.AlignEnd, #marginStart := 80]
      styled "bubble" l
      #packStart (column app) l False False 0
    Reply m t -> do
      body <- newIORef t >>= addReply app m
      fill body t
    Note t -> do
      l <- label t
      set l [#selectable := True]
      styled "note" l
      #packStart (column app) l False False 0
  #showAll (column app)

-- | The frame around a reply: model name, body, and a button copying the source.
addReply :: App -> Text -> IORef Text -> IO Gtk.Box
addReply app model source = do
  box <- vbox 4
  who <- label model
  styled "model" who
  body <- vbox 8
  copy <- copyButton (readIORef source)
  set copy [#halign := Gtk.AlignStart]
  #packStart box who False False 0
  #packStart box body False False 0
  #packStart box copy False False 0
  #packStart (column app) box False False 0
  pure body

-- | Put formatted Markdown into a reply.
fill :: Gtk.Box -> Text -> IO ()
fill body t = do
  renderMarkdown t >>= mapM_ (\w -> #packStart body w False False 0)
  #showAll body

-- | Streamed text goes into the last reply, or starts one. It is shown as typed
-- until the reply ends, then formatted.
addText :: App -> Text -> Text -> IO ()
addText app model piece = readIORef (live app) >>= \l -> case l of
  Just (_, shown, source) -> do
    modifyIORef source (<> T.filter (/= '\0') piece)
    s <- readIORef source
    #setText shown s
    modifyIORef (pending app) $ \es -> case es of
      (Reply m _ : rest) -> Reply m s : rest
      _ -> es
  Nothing -> do
    modifyIORef (pending app) (Reply model piece :)
    source <- newIORef (T.filter (/= '\0') piece)
    body <- addReply app model source
    shown <- label piece
    set shown [#selectable := True]
    #packStart body shown False False 0
    #showAll (column app)
    writeIORef (live app) (Just (body, shown, source))

-- | The reply being streamed is complete: format it.
sealReply :: App -> IO ()
sealReply app = do
  readIORef (live app) >>= mapM_ (\(body, shown, source) -> do
    readIORef source >>= fill body
    #destroy shown)  -- after adding, so the view doesn't jump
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
  modifyIORef (chats app) ((c :) . filter ((/= chatId c) . chatId))
  store app c

busy :: App -> Bool -> IO ()
busy app yes = do
  -- Switching chats mid-reply would put text in the wrong one.
  set (chatList app) [#sensitive := not yes]
  set (newButton app) [#sensitive := not yes]
  set (picker app) [#sensitive := not yes]
  image <- new Gtk.Image [#iconName := if yes then "media-playback-stop-symbolic" else "go-up-symbolic"]
  set (send app) [#image := image, #tooltipText := if yes then "Stop" else "Send (Enter)"]

submit :: App -> IO ()
submit app = do
  buffer <- #getBuffer (input app)
  (from, to) <- #getBounds buffer
  text <- T.strip <$> #getText buffer from to False
  chosen <- selected app
  forM_ chosen $ \(port, model) -> unless (T.null text) $ do
    #setText buffer "" (-1)
    writeIORef (stick app) True
    writeIORef (live app) Nothing
    old <- readIORef (current app)
    now <- getCurrentTime
    let title = if T.null (chatTitle old) then T.take 60 (T.unwords (T.words text)) else chatTitle old
    when (null (chatLog old)) $ do
      forM_ [welcomeTop app, welcomeBottom app] $ \w -> set w [#visible := False]
      set (scroller app) [#visible := True]
    addEntry app (User text)
    -- save the question straight away, so it survives closing the window
    commit app old { chatTitle = title, chatTime = now, chatLog = chatLog old ++ [User text] }
    refreshList app
    busy app True
    let hooks = Hooks
          { onStatus = ui . #setText (status app)
          , onText = ui . addText app model
          , onNote = ui . addNote app
          , askUser = askPermission (window app)
          }
    t <- forkFinally (runTurn (local app) (web app) hooks port model (chatHistory old) text) $ \result -> ui $ do
      case result of
        Right (Just history) -> modifyIORef (current app) (\c -> c { chatHistory = history })
        Right Nothing -> pure ()
        Left e | Just ThreadKilled <- fromException e ->
                   addNote app "Stopped. The model won't remember this exchange."
               | otherwise ->
                   addNote app ("Error: " <> T.take 500 (T.pack (displayException e)))
      sealReply app
      finish app
      readIORef (current app) >>= commit app  -- history may have changed
      writeIORef (worker app) Nothing
      #setText (status app) ""
      busy app False
      refreshList app
    writeIORef (worker app) (Just t)
