{-# LANGUAGE OverloadedStrings, OverloadedLabels, LambdaCase #-}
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
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk

import Diff (inOrder)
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
userBubble text = case pieces text of
  parts | not (all isProse parts) -> do
    -- a full-width bubble, so code and quotes have room
    bubble <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 8, #marginStart := 80]
    styled "bubble" bubble
    forM_ parts $ \part -> do
      w <- case part of
        Plain typed -> selectable typed >>= Gtk.toWidget
        Quote quoted -> selectable quoted >>= \l -> styled "quote" l >> Gtk.toWidget l
        Fenced language source -> codeBlock language source
      #packStart bubble w False False 0
    Gtk.toWidget bubble
  _ -> do
    l <- label text
    set l [#selectable := True, #halign := Gtk.AlignEnd, #marginStart := 80]
    styled "bubble" l
    Gtk.toWidget l
  where
    isProse (Plain _) = True
    isProse _ = False
    selectable s = label s >>= \l -> set l [#selectable := True] >> pure l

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
  , replyRead :: Gtk.Button      -- ^ reads it aloud; hidden until Main shows it
  }

-- | The frame around a reply: model name, folded thinking, body, and a button
-- copying the source.
addReply :: Gtk.Box -> (Text, Text) -> IORef Text -> IO ReplyView
addReply column (title, model) source = do
  box <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 4]
  who <- label title
  unless (title == model) $ set who [#tooltipText := model]
  styled "model" who
  expander <- new Gtk.Expander [#label := "Thinking…"]
  styled "thought" expander
  thought <- label ""
  set thought [#selectable := True, #marginStart := 18]
  #add expander thought
  body <- new Gtk.Box [#orientation := Gtk.OrientationVertical, #spacing := 8]
  buttons <- row Gtk.AlignStart
  copy <- copyButton (readIORef source)
  aloud <- iconButton "audio-volume-high-symbolic" "Read aloud"
  #packStart buttons copy False False 0
  #packStart buttons aloud False False 0
  #packStart box who False False 0
  #packStart box expander False False 0
  #packStart box body False False 0
  #packStart box buttons False False 0
  #packStart column box False False 0
  #showAll box
  #hide expander
  #hide copy
  #hide aloud
  pure (ReplyView expander thought body buttons copy aloud)

showThought :: ReplyView -> Bool -> Text -> IO ()
showThought view finished thought = unless (T.null thought) $ do
  #setText (thoughts view) (inOrder (T.filter (/= '\0') thought))
  #setLabel (thinking view) (Just (if finished then "Thought" else "Thinking…"))
  #show (thoughts view)
  #show (thinking view)

-- | Put formatted Markdown into a reply. Selecting part of it offers to reply
-- to that part: @reply@ gets it marked up as a quotation.
fill :: (Text -> IO ()) -> Gtk.Box -> Text -> IO ()
fill reply body t = do
  widgets <- renderMarkdown t
  forM_ widgets $ \w -> do
    #packStart body w False False 0
    labelsIn w >>= mapM_ (offerReply reply)
  #showAll body

labelsIn :: Gtk.Widget -> IO [Gtk.Label]
labelsIn w = castTo Gtk.Label w >>= \case
  Just l -> do
    canSelect <- get l #selectable
    pure [ l | canSelect ]
  Nothing -> castTo Gtk.Container w >>= \case
    Just inside -> #getChildren inside >>= fmap concat . mapM labelsIn
    Nothing -> pure []

-- | The selected part of a label, as a quotation.
selection :: Gtk.Label -> IO (Maybe Text)
selection l = do
  (found, from, to) <- #getSelectionBounds l
  shown <- #getText l
  code <- #getStyleContext l >>= \c -> #hasClass c "codetext"
  let part = T.dropAround (== '\n') $
        T.take (fromIntegral (to - from)) (T.drop (fromIntegral from) shown)
  pure $ if not found || T.null (T.strip part) then Nothing else Just (quotation code part)

-- | A "Reply" button over a fresh selection, and the same in the right-click menu.
offerReply :: (Text -> IO ()) -> Gtk.Label -> IO ()
offerReply reply l = do
  offered <- newIORef Nothing
  let withdraw = readIORef offered >>= mapM_ (\popover -> do
        writeIORef offered (Nothing :: Maybe Gtk.Popover)
        #destroy popover)
      offer x y = selection l >>= mapM_ (\quote -> do
        withdraw
        popover <- new Gtk.Popover [#relativeTo := l, #modal := False]
        styled "replyto" popover
        button <- new Gtk.Button [#label := "Reply", #canFocus := False]
        styled "flat" button
        _ <- on button #clicked $ do
          #hide popover  -- destroyed later: this is its own button's signal
          reply quote
        #add popover button
        spot <- Gdk.newZeroRectangle
        set spot [#x := round x, #y := round y, #width := 1, #height := 1]
        #setPointingTo popover spot
        #setPosition popover Gtk.PositionTypeTop
        writeIORef offered (Just popover)
        #showAll popover)
  _ <- on l #buttonPressEvent $ \_ -> withdraw >> pure False
  _ <- on l #buttonReleaseEvent $ \event -> do
    which <- get event #button
    x <- get event #x
    y <- get event #y
    -- once the label has settled what is selected
    when (which == 1) $ ui (offer x y)
    pure False
  _ <- on l #focusOutEvent $ \_ -> withdraw >> pure False
  _ <- on l #populatePopup $ \menu -> selection l >>= mapM_ (\quote -> do
    item <- new Gtk.MenuItem [#label := "Reply"]
    _ <- on item #activate (reply quote)
    divider <- new Gtk.SeparatorMenuItem []
    #prepend menu divider
    #prepend menu item
    #show divider
    #show item)
  pure ()
