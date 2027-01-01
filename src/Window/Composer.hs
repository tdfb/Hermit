{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}

-- | The message box: its text, quoting a reply, and editing your last message.
module Window.Composer (composed, setComposed, replyTo, startEdit, cancelEdit) where

import Control.Monad
import Data.Maybe (isNothing)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T

import Store

import Window.State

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
  forM_ (rewind c) $ \(_, text) -> when (isNothing running) $ do
    already <- readIORef (editing app)
    when (isNothing already) $ composed app >>= writeIORef (editing app) . Just
    setComposed app text
    #setText (status app) "Editing your last message. Enter sends it and replaces what followed; Esc cancels."
    #grabFocus (input app)

-- | Put back whatever was in the message box.
cancelEdit :: App -> IO ()
cancelEdit app = readIORef (editing app) >>= mapM_ (\draft -> do
  writeIORef (editing app) Nothing
  setComposed app draft
  #setText (status app) "")
