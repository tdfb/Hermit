{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels, ScopedTypeVariables #-}

-- | Showing the chat, and sending a message in it.
module Window.Conversation (render, submit, warm) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Aeson.Types (Pair)
import Data.Time
import qualified GI.Gtk as Gtk
import System.FilePath ((</>))
import Text.Read (readMaybe)

import Agent
import Attach
import Context
import Net (reasoningFields, searchAvailable)
import Settings
import Skills
import Store
import Tools
import Transcript (smallButton)
import Widgets

import Window.Access
import Window.Composer
import Window.Models
import Window.Reply
import Window.State
import Window.Usage
import Window.Voice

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
      writeIORef (measured app) ("", 0)
      render app
      sendMessage app port model before text
    (Nothing, Nothing, _) -> #setText (status app) "No model is available yet."
    _ -> pure ()

busy :: App -> Bool -> IO ()
busy app yes = do
  -- Switching chats mid-reply would put text in the wrong one.
  set (chatList app) [#sensitive := not yes]
  set (newButton app) [#sensitive := not yes]
  set (picker app) [#sensitive := not yes]
  set (effort app) [#sensitive := not yes]
  set (attach app) [#sensitive := not yes]
  set (commandsOn app) [#sensitive := not yes && isJust (boxed app)]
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
        writeIORef (measured app) ("", 0)  -- counted with the message being replaced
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

-- | What asks the model to think as hard as you have chosen.
reasoning :: App -> Int -> Text -> IO [Pair]
reasoning app port model = do
  listed <- readIORef (efforts app)
  level <- #getActiveId (effort app)
  pure $ case (listed, level) of
    (Just (whose, how), Just name) | whose == (port, model) -> reasoningFields how name
    _ -> []

-- | What this chat lets the model use. The returned action looks for the search
-- server, so run it off the window's thread.
setupFor :: App -> Chat -> IO (IO Setup)
setupFor app c = do
  standing <- maybe "" (T.take 8000) <$> loadSetting "instructions.txt"
  chosenModes <- maybe [] readModes <$> loadSetting "tools"
  allowedHere <- granted app (chatId c)
  found <- configDir >>= listSkills . (</> "skills")
  searchAt <- (>>= readMaybe . T.unpack) <$> loadSetting "searchport"
  pure $ do
    let searching = fromMaybe 8888 searchAt
    answering <- searchAvailable (local app) searching
    pure Setup
      { folders = chatFolders c, commands = chatCommands c, sandbox = boxed app
      , modes = chosenModes, skills = found
      , searchPort = if answering then Just searching else Nothing
      , allowed = allowedHere, instructions = standing }

-- | Called as you type. Before a chat's first message, have the server read what
-- comes before your words. Again after a minute, since another program may have
-- used the server in between.
warm :: App -> IO ()
warm app = do
  running <- readIORef (worker app)
  c <- readIORef (current app)
  draft <- composed app
  chosen <- selected app
  forM_ chosen $ \(port, model) ->
    when (isNothing running && null (chatHistory c) && not (T.null (T.strip draft))) $ do
      thinking <- reasoning app port model
      now <- getCurrentTime
      let what = show (chatId c, port, model, thinking, chatFolders c, chatCommands c)
      (before, at) <- readIORef (warmed app)
      when (what /= before || diffUTCTime now at > 60) $ do
        writeIORef (warmed app) (what, now)
        prepare <- setupFor app c
        void . forkIO $ (prepare >>= warmUp (local app) port model thinking)
          `catch` \(_ :: SomeException) -> pure ()  -- the message itself will report it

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
  relist app
  busy app True
  let hooks = Hooks
        { onStatus = ui . #setText (status app)
        , onText = ui . addText app model
        , onThought = ui . addThought app model
        , onNote = ui . addNote app
        , onFull = askRoom (window app)
        , askUser = askTool (window app)
        }
  thinking <- reasoning app port model
  prepare <- setupFor app old
  (ident, counted) <- readIORef (measured app)
  let before = if ident == chatId old && counted > 0 then Just counted else Nothing
  let turn = do
        setup <- prepare
        runTurn (local app) (web app) hooks port model thinking setup before (chatHistory old) text
  t <- forkFinally turn $ \result -> ui $ do
    case result of
      Right (Just (history, prompt, summarized)) -> do
        -- after a summary, taking a message back cuts to just after it
        let recut (User said _) | summarized = User said (Just 2)
            recut kept = kept
        modifyIORef (current app) (\c -> c { chatHistory = history, chatLog = map recut (chatLog c) })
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
    relist app
    checkContext app
    measureContext app port model
  writeIORef (worker app) (Just t)
