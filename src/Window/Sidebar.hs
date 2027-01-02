{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels, ScopedTypeVariables #-}

-- | The list of saved chats, and moving between them.
module Window.Sidebar (refreshList, startNew, startTemporary, openChat) where

import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk

import Export
import Store
import Widgets

import Window.Composer
import Window.Conversation
import Window.Models
import Window.State
import Window.Usage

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
           when yes $ try (deleteChat (chatId c)) >>= \case
             Left (e :: IOException) ->
               #setText (status app) ("Couldn't delete the chat: " <> T.pack (displayException e))
             Right () -> do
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
