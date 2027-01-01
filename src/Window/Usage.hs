{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | The ring that shows how much of the context is used.
module Window.Usage (checkContext, measureContext) where

import Control.Concurrent
import Control.Monad
import Data.IORef
import Data.Maybe (isNothing)
import Data.Text (Text)

import Context
import Net (contextLength)
import Store
import Widgets

import Window.Composer
import Window.Models
import Window.State

-- | Fill the ring by how much of the model's context the chat takes, with what
-- is in the message box. Only lengths seen after a reply here are used, since
-- another program may have loaded the model differently. While a reply is
-- coming the ring stays as it was, since the chat is not yet updated.
checkContext :: App -> IO ()
checkContext app = readIORef (worker app) >>= \running -> when (isNothing running) $ do
  chosen <- selected app
  known <- readIORef (contexts app)
  c <- readIORef (current app)
  (ident, counted) <- readIORef (measured app)
  draft <- composed app
  let used = max (estimate (chatHistory c)) (if ident == chatId c then counted else 0)
             + textTokens draft
  case chosen >>= (`lookup` known) of
    Just size -> gauge app (Just (fromIntegral used / fromIntegral size)) (describe size used)
    Nothing -> gauge app Nothing "Context use shows here after a reply, if the server reports its context length."

-- | After a reply, ask what context length the model is running with.
measureContext :: App -> Int -> Text -> IO ()
measureContext app port model = void $ forkIO $
  contextLength (local app) port model >>= mapM_ (\size -> ui $ do
    modifyIORef (contexts app) ((((port, model), size) :) . filter ((/= (port, model)) . fst))
    checkContext app)
