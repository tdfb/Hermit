{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | What the window knows: its widgets and its state, shared by the modules beside this one.
module Window.State (App (..), Hearing (..), Live (..), Queue (..), hbox, vbox, store, commit, relist) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import qualified GI.Gtk as Gtk
import Network.HTTP.Client (Manager)

import Net (Reasoning)
import Room (Choice)
import Sandbox
import Speech
import Store
import Transcript (ReplyView (..))
import Vault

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
  , relister :: IORef (IO ())        -- redraws the list of chats
  , warmed :: IORef (String, UTCTime) -- what the server last read ahead, and when
  , queue :: Queue                    -- a message typed while a reply is coming
  , roomChoices :: IORef [(Text, Choice)] -- per chat: what to do when the context fills
  }

data Queue = Queue
  { queued :: IORef (Maybe Text)      -- sent when the reply is done
  , hurried :: IORef Bool             -- you asked for it to be sent now
  , tooling :: IORef Bool             -- between steps, so it can be handed in without stopping
  , showQueued :: IO ()               -- bring the row that shows it up to date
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

hbox, vbox :: Int32 -> IO Gtk.Box
hbox n = new Gtk.Box [#orientation := Gtk.OrientationHorizontal, #spacing := n]

vbox n = new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := n]

store :: App -> Chat -> IO ()
store app c = saveChat (vault app) c `catch` \e ->
  #setText (status app) ("Couldn't save the chat: " <> T.pack (displayException (e :: IOException)))

commit :: App -> Chat -> IO ()
commit app c = do
  writeIORef (current app) c
  unless (chatTemporary c) $ do  -- temporary chats stay out of the list too
    modifyIORef (chats app) ((c :) . filter ((/= chatId c) . chatId))
    store app c

-- | Redraw the list of chats. The sidebar sets how: it uses the conversation,
-- so the conversation can't use it directly.
relist :: App -> IO ()
relist app = join (readIORef (relister app))
