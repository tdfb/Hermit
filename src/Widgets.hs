{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

-- | Small GTK helpers and dialogs.
module Widgets
  ( ui, styled, iconButton, copyButton, label, askPermission, confirm, promptText
  , unlock
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified GI.Gdk as Gdk
import qualified GI.GLib as GLib
import qualified GI.Gtk as Gtk
import qualified GI.Pango as Pango
import Network.URI (URI)

import Net (showUrl, urlHost)
import Vault

-- | Run an action on the GTK thread. Safe to call from any thread.
ui :: IO () -> IO ()
ui act = void $ GLib.idleAdd GLib.PRIORITY_DEFAULT_IDLE (act >> pure False)

-- | Add a CSS class.
styled :: Gtk.IsWidget w => Text -> w -> IO ()
styled cls w = Gtk.widgetGetStyleContext w >>= \c -> Gtk.styleContextAddClass c cls

iconButton :: Text -> Text -> IO Gtk.Button
iconButton icon tip = do
  image <- new Gtk.Image [#iconName := icon]
  b <- new Gtk.Button [#image := image, #alwaysShowImage := True, #tooltipText := tip]
  styled "flat" b
  pure b

-- | Puts the text on the clipboard when clicked.
copyButton :: IO Text -> IO Gtk.Button
copyButton text = do
  b <- iconButton "edit-copy-symbolic" "Copy"
  _ <- on b #clicked $ do
         board <- Gdk.atomIntern "CLIPBOARD" False >>= Gtk.clipboardGet
         s <- text
         #setText board s (-1)
  pure b

-- | A wrapping, left-aligned label showing plain text (never markup).
label :: Text -> IO Gtk.Label
label s = new Gtk.Label
  [ #label := T.filter (/= '\0') s, #wrap := True, #wrapMode := Pango.WrapModeWordChar
  , #xalign := 0, #maxWidthChars := 72 ]

dialogWith :: Gtk.Window -> Text -> Text -> Text -> IO (Gtk.Dialog, Gtk.Box, Gtk.Widget)
dialogWith parent title no yes = do
  dialog <- new Gtk.Dialog
    [#title := title, #modal := True, #transientFor := parent, #defaultWidth := 420]
  cancel <- #addButton dialog no 0
  _ <- #addButton dialog yes 1
  area <- #getContentArea dialog
  set area [#spacing := 8, #margin := 12]
  pure (dialog, area, cancel)

-- | Yes/no question that defaults to no.
confirm :: Gtk.Window -> Text -> Text -> IO Bool
confirm parent question yes = do
  (dialog, area, cancel) <- dialogWith parent question "Cancel" yes
  text <- label question
  #packStart area text False False 0
  #showAll dialog
  #grabFocus cancel
  r <- #run dialog
  #destroy dialog
  pure (r == 1)

promptText :: Gtk.Window -> Text -> Text -> IO (Maybe Text)
promptText parent title current = do
  (dialog, area, _) <- dialogWith parent title "Cancel" "Save"
  input <- new Gtk.Entry [#text := current, #activatesDefault := True]
  #packStart area input False False 0
  #setDefaultResponse dialog 1
  #showAll dialog
  r <- #run dialog
  typed <- T.strip <$> #getText input
  #destroy dialog
  pure (if r == 1 && not (T.null typed) then Just typed else Nothing)

-- | Ask for the passphrase, or for a new one on first run. 'Nothing' means quit.
unlock :: IO (Maybe Key)
unlock = do
  exists <- vaultExists
  dialog <- new Gtk.Dialog
    [ #title := "Hermit", #defaultWidth := 400, #windowPosition := Gtk.WindowPositionCenter ]
  _ <- #addButton dialog "Quit" 0
  _ <- #addButton dialog (if exists then "Unlock" else "Set passphrase") 1
  area <- #getContentArea dialog
  set area [#spacing := 8, #margin := 14]
  intro <- label $ if exists
    then "Enter your passphrase to open your chats."
    else "Choose a passphrase to encrypt your saved chats. You will need it every time Hermit opens. If you forget it, the chats can't be recovered."
  let field placeholder = new Gtk.Entry
        [ #visibility := False, #placeholderText := placeholder, #activatesDefault := True
        , #inputPurpose := Gtk.InputPurposePassword ]
  first <- field "Passphrase"
  again <- field "Repeat passphrase"
  problem <- label ""
  styled "note" problem
  #packStart area intro False False 0
  #packStart area first False False 0
  unless exists $ #packStart area again False False 0
  #packStart area problem False False 0
  #setDefaultResponse dialog 1
  #showAll dialog

  let complain s = #setText problem s >> #grabFocus first >> ask
      ask = do
        r <- #run dialog
        if r /= 1 then pure Nothing else do
          one <- #getText first
          two <- #getText again
          if exists
            then attempt (openVault one) >>= \result -> case result of
              Left e -> complain e
              Right Nothing -> #setText first "" >> complain "Wrong passphrase."
              Right (Just key) -> pure (Just key)
            else if T.length one < 8 then complain "Use at least 8 characters."
            else if one /= two then complain "The two passphrases don't match."
            else attempt (createVault one) >>= either complain (pure . Just)
      attempt act = either (\e -> Left (T.pack (displayException (e :: IOException)))) Right <$> try act
  key <- ask
  #destroy dialog
  pure key

-- | Block the calling (worker) thread until you click. Anything but "Allow once" is a no.
askPermission :: Gtk.Window -> URI -> IO Bool
askPermission parent uri = do
  answer <- newEmptyMVar
  open <- newIORef Nothing
  ui $ do
    (dialog, area, deny) <- dialogWith parent "Allow web request?" "Deny" "Allow once"
    set dialog [#defaultWidth := 520]
    heading <- label ("The model wants to connect to " <> urlHost uri)
    hint <- label "The full address is sent over the internet. Check it doesn't contain anything from your chat that you want to keep private."
    box <- new Gtk.ScrolledWindow [#shadowType := Gtk.ShadowTypeIn, #minContentHeight := 90]
    address <- new Gtk.TextView [#editable := False, #wrapMode := Gtk.WrapModeChar]
    b <- #getBuffer address
    #setText b (showUrl uri) (-1)
    #add box address
    #packStart area heading False False 0
    #packStart area box True True 0
    #packStart area hint False False 0

    #setDefaultResponse dialog 0
    _ <- on dialog #response $ \r -> do
      _ <- tryPutMVar answer (r == 1)
      #destroy dialog
    writeIORef open (Just dialog)
    #showAll dialog
    #grabFocus deny
  takeMVar answer `onException` ui (readIORef open >>= mapM_ #destroy)
