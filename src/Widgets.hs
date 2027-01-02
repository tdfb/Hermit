{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

-- | Small GTK helpers and dialogs.
module Widgets
  ( ui, onUi, styled, iconButton, copyButton, label, askTool, askRoom, toolSettings, confirm, promptText
  , alert, askOldPassphrase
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
import Agent (Answer (..), Ask (..), maxReadBytes, maxWorkRounds)
import Diff (visible)
import Room (Choice (..), timesAllowed)
import Tools
import Vault

-- | Run an action on the GTK thread. Safe to call from any thread.
ui :: IO () -> IO ()
ui act = void $ GLib.idleAdd GLib.PRIORITY_DEFAULT_IDLE (act >> pure False)

-- | Run an action on the GTK thread and wait for its result. Only for other
-- threads: from the GTK thread this would never return.
onUi :: IO a -> IO a
onUi act = do
  result <- newEmptyMVar
  ui (act >>= putMVar result)
  takeMVar result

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
         #setText board (T.filter (/= '\0') s) (-1)  -- GTK would stop at a NUL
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

-- | A message with only a way out.
alert :: Text -> IO ()
alert message = do
  dialog <- new Gtk.Dialog
    [ #title := "Hermit", #defaultWidth := 420, #windowPosition := Gtk.WindowPositionCenter ]
  _ <- #addButton dialog "Quit" 0
  area <- #getContentArea dialog
  set area [#spacing := 8, #margin := 14]
  text <- label message
  #packStart area text False False 0
  #showAll dialog
  _ <- #run dialog
  #destroy dialog

-- | Only for chats saved by the build that used a passphrase. 'Nothing' means quit.
askOldPassphrase :: IO (Maybe Key)
askOldPassphrase = do
  dialog <- new Gtk.Dialog
    [ #title := "Hermit", #defaultWidth := 400, #windowPosition := Gtk.WindowPositionCenter ]
  _ <- #addButton dialog "Quit" 0
  _ <- #addButton dialog "Move my chats" 1
  area <- #getContentArea dialog
  set area [#spacing := 8, #margin := 14]
  intro <- label "Enter your passphrase one last time. Your chats will move to your Ubuntu login and you won't be asked again."
  field <- new Gtk.Entry
    [ #visibility := False, #placeholderText := "Passphrase", #activatesDefault := True
    , #inputPurpose := Gtk.InputPurposePassword ]
  problem <- label ""
  styled "note" problem
  #packStart area intro False False 0
  #packStart area field False False 0
  #packStart area problem False False 0
  #setDefaultResponse dialog 1
  #showAll dialog

  let complain s = #setText field "" >> #setText problem s >> #grabFocus field >> ask
      ask = do
        r <- #run dialog
        if r /= 1 then pure Nothing else do
          typed <- #getText field
          result <- try (openPassphraseVault typed)
          case result of
            Left e -> complain (T.pack (displayException (e :: IOException)))
            Right Nothing -> complain "Wrong passphrase."
            Right (Just key) -> pure (Just key)
  key <- ask
  #destroy dialog
  pure key

-- | Block the calling (worker) thread until you click. Closing the box is a no.
askTool :: Gtk.Window -> Ask -> IO Answer
askTool parent ask = do
  answer <- newEmptyMVar
  open <- newIORef Nothing
  ui $ do
    (dialog, area, no) <- dialogWith parent (askTitle ask) "No" "Yes"
    when (askAlways ask) $ void (#addButton dialog "Allow for the rest of this chat" 2)
    set dialog [#defaultWidth := 640]
    heading <- label (visible (askHeading ask))
    hint <- label (askHint ask)
    styled "note" hint
    box <- new Gtk.ScrolledWindow
      [ #shadowType := Gtk.ShadowTypeIn, #minContentHeight := 90, #maxContentHeight := 360
      , #propagateNaturalHeight := True, #overlayScrolling := False ]  -- the bar stays in sight
    body <- new Gtk.TextView [#editable := False, #wrapMode := Gtk.WrapModeChar, #monospace := True]
    b <- #getBuffer body
    #setText b (visible (askBody ask)) (-1)
    #add box body
    #packStart area heading False False 0
    #packStart area box True True 0
    #packStart area hint False False 0

    #setDefaultResponse dialog 0
    _ <- on dialog #response $ \r -> do
      _ <- tryPutMVar answer (case r of 1 -> Yes; 2 -> Always; _ -> No)
      #destroy dialog
    writeIORef open (Just dialog)
    #showAll dialog
    #grabFocus no
  takeMVar answer `onException` ui (readIORef open >>= mapM_ #destroy)

-- | Ask what to do about a nearly full context, and block until you choose.
-- Closing the box is the same as 'Answer now', and is never remembered.
-- Returns the choice, and whether to keep to it for the rest of the chat.
-- 'again' says that you already ticked one, which can't be done this time.
askRoom :: Gtk.Window -> Bool -> Int -> Int -> Int -> IO (Choice, Bool)
askRoom parent again used size reads' = do
  answer <- newEmptyMVar
  open <- newIORef Nothing
  ui $ do
    (dialog, area, later) <- dialogWith parent "The context is nearly full" "Answer now" "Summarize"
    when (reads' > 0) $ void (#addButton dialog "Drop old reads" 2)
    heading <- label $ if used * 4 > size * 3
      then "About " <> T.pack (show used) <> " of " <> T.pack (show size) <> " tokens are used."
      else "The server says this chat no longer fits in its context."
    body <- label $ T.intercalate "\n\n" $
      [ "Drop old reads: what earlier tool calls brought back is replaced by a note. The model can call them again."
      | reads' > 0 ] ++
      [ "Summarize: the model writes a summary and carries on from it. Details can be lost."
      , "Answer now: it stops reading and replies with what it has."
      , "Your chat on screen stays as it is." ]
    set body [#maxWidthChars := 60]
    keep <- new Gtk.CheckButton [#label := "Do this for the rest of this chat"]
    limits <- label $ T.concat
      [ if again then "What you ticked can't be done this time. " else ""
      , "Ticked: done without asking, up to ", count (timesAllowed True)
      , " times in a reply, then the model is told to answer. A reply also stops at "
      , count maxWorkRounds, " rounds of tool calls or ", count (maxReadBytes `div` 1024)
      , " KB read. Unticked: asked up to ", count (timesAllowed False)
      , " times. Forgotten when Hermit closes." ]
    set limits [#maxWidthChars := 60]
    styled "dim-label" limits
    #packStart area heading False False 0
    #packStart area body False False 0
    #packStart area keep False False 0
    #packStart area limits False False 0
    #setDefaultResponse dialog 0
    _ <- on dialog #response $ \r -> do
      -- closing the window is not a choice to remember
      kept <- (r >= 0 &&) <$> get keep #active
      _ <- tryPutMVar answer (case r of 1 -> Summarize; 2 -> DropReads; _ -> AnswerNow, kept)
      #destroy dialog
    writeIORef open (Just dialog)
    #showAll dialog
    #grabFocus later
  takeMVar answer `onException` ui (readIORef open >>= mapM_ #destroy)
  where count = T.pack . show

-- | Choose, for each tool, whether it goes ahead, asks or isn't offered.
-- Returns the new choices, or Nothing if cancelled.
toolSettings :: Gtk.Window -> [(Text, Mode)] -> Text -> IO (Maybe [(Text, Mode)])
toolSettings parent chosen note = do
  (dialog, area, _) <- dialogWith parent "Tools" "Cancel" "Save"
  grid <- new Gtk.Grid [#columnSpacing := 16, #rowSpacing := 4]
  rows <- forM (zip [0 ..] allTools) $ \(i, tool) -> do
    name <- label (summary tool <> "\n" <> toolName tool)
    set name [#hexpand := True]
    box <- new Gtk.ComboBoxText [#valign := Gtk.AlignCenter]
    forM_ (choices tool) $ \m -> #append box (Just (modeLabel m)) (modeLabel m)
    _ <- #setActiveId box (Just (modeLabel (modeOf chosen tool)))
    #attach grid name 0 i 1 1
    #attach grid box 1 i 1 1
    pure (tool, box)
  scroll <- new Gtk.ScrolledWindow
    [#hscrollbarPolicy := Gtk.PolicyTypeNever, #minContentHeight := 420]
  #add scroll grid
  said <- label note
  styled "note" said
  #packStart area scroll True True 0
  #packStart area said False False 0
  #showAll dialog
  r <- #run dialog
  picked <- forM rows $ \(tool, box) -> do
    now <- #getActiveId box
    pure [ (toolName tool, m) | m <- choices tool, Just (modeLabel m) == now ]
  #destroy dialog
  pure (if r == 1 then Just (concat picked) else Nothing)
