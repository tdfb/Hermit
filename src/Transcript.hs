{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

-- | The widgets for one message in the conversation.
module Transcript
  ( addUser, addNote, ReplyView (..), addReply, showThought, fill, smallButton
  ) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified GI.Gtk as Gtk

import Markdown
import Widgets

smallButton :: Text -> Text -> IO () -> IO Gtk.Button
smallButton icon tip act = do
  b <- iconButton icon tip
  _ <- on b #clicked act
  pure b

row :: Gtk.Align -> IO Gtk.Box
row align = new Gtk.Box [#orientation := Gtk.OrientationHorizontal, #spacing := 2, #halign := align]

-- | Your message: what you typed, with code blocks drawn as such. Long ones,
-- such as a dropped file, are folded. Returns the row underneath, for buttons.
addUser :: Gtk.Box -> Text -> IO Gtk.Box
addUser column text = do
  box <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 2]
  let ls = T.lines text
      long = length ls > 15 || T.length text > 1500
      folded = T.take 300 (T.unlines (take 5 ls)) <> "…"
  holder <- new Gtk.Box [#orientation := Gtk.OrientationVertical]
  #packStart box holder False False 0
  let draw shown = do
        #getChildren holder >>= mapM_ #destroy
        bubble <- userBubble (T.filter (/= '\0') shown)
        #packStart holder bubble False False 0
        #showAll holder
  draw (if long then folded else text)
  buttons <- row Gtk.AlignEnd
  when long $ do
    let more = "Show all " <> T.pack (show (length ls)) <> " lines"
    open <- newIORef False
    toggle <- new Gtk.Button [#label := more, #halign := Gtk.AlignEnd]
    styled "flat" toggle
    _ <- on toggle #clicked $ do
      now <- not <$> readIORef open
      writeIORef open now
      draw (if now then text else folded)
      set toggle [#label := if now then "Show less" else more]
    #packStart box toggle False False 0
  #packStart box buttons False False 0
  #packStart column box False False 0
  #showAll box
  pure buttons

userBubble :: Text -> IO Gtk.Widget
userBubble text = case fences text of
  parts | any isCode parts -> do
    -- a full-width bubble, so the code has room
    bubble <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 8, #marginStart := 80]
    styled "bubble" bubble
    forM_ parts $ \part -> do
      w <- case part of
        Left prose -> label prose >>= \l -> set l [#selectable := True] >> Gtk.toWidget l
        Right (language, source) -> codeBlock language source
      #packStart bubble w False False 0
    Gtk.toWidget bubble
  _ -> do
    l <- label text
    set l [#selectable := True, #halign := Gtk.AlignEnd, #marginStart := 80]
    styled "bubble" l
    Gtk.toWidget l
  where isCode = either (const False) (const True)

addNote :: Gtk.Box -> Text -> IO ()
addNote column s = do
  l <- label s
  set l [#selectable := True]
  styled "note" l
  #packStart column l False False 0
  #show l

data ReplyView = ReplyView
  { thinking :: Gtk.Expander     -- ^ hidden until there is something in it
  , thoughts :: Gtk.Label
  , replyBody :: Gtk.Box
  , replyButtons :: Gtk.Box
  , replyCopy :: Gtk.Button
  }

-- | The frame around a reply: model name, folded thinking, body, and a button
-- copying the source.
addReply :: Gtk.Box -> Text -> IORef Text -> IO ReplyView
addReply column model source = do
  box <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 4]
  who <- label model
  styled "model" who
  expander <- new Gtk.Expander [#label := "Thinking…"]
  styled "thought" expander
  thought <- label ""
  set thought [#selectable := True, #marginStart := 18]
  #add expander thought
  body <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 8]
  buttons <- row Gtk.AlignStart
  copy <- copyButton (readIORef source)
  #packStart buttons copy False False 0
  #packStart box who False False 0
  #packStart box expander False False 0
  #packStart box body False False 0
  #packStart box buttons False False 0
  #packStart column box False False 0
  #showAll box
  #hide expander
  #hide copy
  pure (ReplyView expander thought body buttons copy)

showThought :: ReplyView -> Bool -> Text -> IO ()
showThought view finished thought = unless (T.null thought) $ do
  #setText (thoughts view) (T.filter (/= '\0') thought)
  #setLabel (thinking view) (Just (if finished then "Thought" else "Thinking…"))
  #show (thoughts view)
  #show (thinking view)

-- | Put formatted Markdown into a reply.
fill :: Gtk.Box -> Text -> IO ()
fill body t = do
  renderMarkdown t >>= mapM_ (\w -> #packStart body w False False 0)
  #showAll body
