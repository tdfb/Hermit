{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Finding the model server and choosing a model.
module Window.Models (discover, selected, showWelcome, titles, showLevels, showFolder, selectModelOf) where

import Control.Concurrent
import Control.Monad
import Data.IORef
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (getHomeDirectory)

import Names (modelTitle)
import Net (listModels, modelFolder, reasoningLevels)
import Settings
import Store
import Widgets

import Window.State

-- | "a", or "a, b or c".
oneOf :: [Text] -> Text
oneOf [] = ""
oneOf [a] = a
oneOf as = T.intercalate ", " (init as) <> " or " <> last as

-- | Look for a model server, and keep looking until one answers.
discover :: App -> [Int] -> IO ()
discover app ports = look False
  where
    look told = do
      found <- concat <$> forM ports (\p -> map ((,) p) <$> listModels (local app) p)
      if null found
        then do
          unless told $ ui $ #setText (status app) $
            "Waiting for a model server on 127.0.0.1, port "
            <> oneOf (map (T.pack . show) ports)
            <> ". Start Ollama, LM Studio or llama-server."
          threadDelay 3000000
          look True
        else ui $ do
          when told $ #setText (status app) ""
          remembered <- loadSetting "model"
          writeIORef (models app) found
          writeIORef (picking app) True
          title <- titles app
          forM_ found $ \(_, m) -> #appendText (picker app) (title m)
          writeIORef (picking app) False
          pickModel app (fromMaybe 0 (remembered >>= (`elemIndex` map snd found)))
          selectModelOf app =<< readIORef (current app)
          showWelcome app

pickModel :: App -> Int -> IO ()
pickModel app i = do
  writeIORef (picking app) True
  #setActive (picker app) (fromIntegral i)
  writeIORef (picking app) False

selected :: App -> IO (Maybe (Int, Text))
selected app = do
  i <- #getActive (picker app)
  found <- readIORef (models app)
  pure $ if i >= 0 && fromIntegral i < length found then Just (found !! fromIntegral i) else Nothing

showWelcome :: App -> IO ()
showWelcome app = do
  chosen <- selected app
  title <- titles app
  #setText (welcome app) (maybe "Hermit" (title . snd) chosen)
  -- the full name stays a hover away
  #setTooltipText (picker app) (snd <$> chosen)

-- | What to call each model, given the ones on offer now.
titles :: App -> IO (Text -> Text)
titles app = modelTitle . map snd <$> readIORef (models app)

-- | Offer the chosen model's reasoning levels, if it has any. Your last choice
-- is kept for every model that has it.
showLevels :: App -> IO ()
showLevels app = do
  chosen <- selected app
  writeIORef (efforts app) Nothing
  #hide (effort app)
  forM_ chosen $ \(port, model) -> forkIO $ do
    found <- reasoningLevels (local app) port model
    forM_ found $ \(how, names, usual) -> ui $ do
      now <- selected app
      when (now == chosen) $ do
        saved <- loadSetting "reasoning"
        writeIORef (picking app) True
        #removeAll (effort app)
        forM_ names $ \n -> #append (effort app) (Just n) ("Reasoning: " <> n)
        _ <- #setActiveId (effort app) (Just (maybe usual (\s -> if s `elem` names then s else usual) saved))
        writeIORef (picking app) False
        writeIORef (efforts app) (Just ((port, model), how))
        #show (effort app)

-- | Say beside the model's name where the server keeps it.
showFolder :: App -> IO ()
showFolder app = do
  chosen <- selected app
  #setText (folder app) ""
  #setTooltipText (folder app) Nothing
  forM_ chosen $ \(port, model) -> forkIO $ do
    found <- modelFolder (local app) port model
    home <- T.pack <$> getHomeDirectory
    forM_ found $ \path -> ui $ do
      now <- selected app
      when (now == chosen) $ do  -- you may have picked another meanwhile
        let short = case T.stripPrefix home path of
              Just rest | T.take 1 rest `elem` ["/", "\\"] -> "~" <> rest
              _ -> path
        #setText (folder app) (T.filter (/= '\0') short)
        #setTooltipText (folder app) (Just ("Stored in " <> T.filter (/= '\0') path))

-- | Pick the model a chat was last answered by, if the server still has it.
selectModelOf :: App -> Chat -> IO ()
selectModelOf app c = do
  found <- map snd <$> readIORef (models app)
  case [ m | Reply m _ _ <- reverse (chatLog c) ] of
    (m : _) | Just i <- elemIndex m found -> pickModel app i
    _ -> pure ()
