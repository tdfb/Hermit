{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Speaking your messages and reading replies aloud.
module Window.Voice (talk, forget, silence, hush, offerReading, readOut) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified GI.Gtk as Gtk

import Settings
import Speakable
import Speech
import Transcript (ReplyView (..))
import Widgets

import Window.Composer
import Window.State

icon :: Gtk.Button -> Text -> Text -> IO ()
icon button name tip = do
  image <- new Gtk.Image [#iconName := name]
  set button [#image := image, #tooltipText := tip]

-- | The microphone button: start listening, or write down what was said.
talk :: App -> IO ()
talk app = readIORef (hearing app) >>= \case
  Silent -> do
    hush app
    record (speech app) (ui (writeDown app)) >>= \case
      Nothing -> #setText (status app) "The microphone can't be used."
      Just recording -> do
        writeIORef (hearing app) (Listening recording)
        icon (mic app) "media-playback-stop-symbolic" "Done speaking (Esc cancels)"
        #setText (status app) "Listening… click the square when you're done."
  Listening _ -> writeDown app
  Writing _ _ -> pure ()

-- | End the recording and put its words in the message box, for you to send.
writeDown :: App -> IO ()
writeDown app = readIORef (hearing app) >>= \case
  Listening recording -> do
    set (mic app) [#sensitive := False]
    #setText (status app) "Writing it down…"
    language <- loadSetting "speechlanguage"
    done <- newEmptyMVar
    let write = finishRecording recording
          >>= maybe (pure Nothing) (fmap Just . transcribe (speech app) language)
    thread <- flip forkFinally (\_ -> putMVar done ()) $ do
      result <- try write
      ui $ do
        writeIORef (hearing app) Silent
        set (mic app) [#sensitive := True]
        icon (mic app) "audio-input-microphone-symbolic" "Speak your message"
        case result of
          Left e -> #setText (status app)
            ("Couldn't write that down: " <> T.take 300 (T.pack (displayException (e :: SomeException))))
          Right Nothing -> #setText (status app) "Nothing was recorded. Check the microphone."
          Right (Just "") -> #setText (status app) "Didn't catch anything."
          Right (Just said) -> do
            #setText (status app) ""
            draft <- T.stripEnd <$> composed app
            setComposed app (if T.null draft then said else draft <> " " <> said)
            #grabFocus (input app)
    writeIORef (hearing app) (Writing thread done)
  _ -> pure ()

-- | Drop a recording without writing it down.
forget :: App -> IO ()
forget app = readIORef (hearing app) >>= \case
  Listening recording -> do
    writeIORef (hearing app) Silent
    _ <- finishRecording recording
    icon (mic app) "audio-input-microphone-symbolic" "Speak your message"
    #setText (status app) ""
  _ -> pure ()

-- | Stop recording and reading as the window closes, without touching it.
silence :: App -> IO ()
silence app = do
  readIORef (talking app) >>= mapM_ (\(_, thread, _) -> killThread thread)
  readIORef (hearing app) >>= \case
    Listening recording -> void (finishRecording recording)
    -- waited for, so that the recording's file is removed
    Writing thread done -> killThread thread >> takeMVar done
    Silent -> pure ()

-- | Stop reading aloud.
hush :: App -> IO ()
hush app = readIORef (talking app) >>= mapM_ (\(_, thread, tidy) -> do
  writeIORef (talking app) Nothing
  _ <- forkIO (killThread thread)  -- can block, so not on the GTK thread
  tidy)

-- | Offer to read a reply, once there is something in it.
offerReading :: App -> ReplyView -> IORef Text -> IO ()
offerReading app view source = do
  text <- readIORef source
  unless (T.null text || null (voices (speech app)) || isNothing (player (speech app))) $ do
    let button = replyRead view
    #show button
    _ <- on button #clicked $ do
      now <- readIORef (talking app)
      case now of
        Just (which, _, _) | which == source -> hush app
        _ -> readOut app button source
    writeIORef (newest app) (Just (button, source))

readOut :: App -> Gtk.Button -> IORef Text -> IO ()
readOut app button source = do
  hush app
  text <- speakable <$> readIORef source
  listening <- readIORef (hearing app) >>= \case
    Listening _ -> pure True
    _ -> pure False
  -- it would be heard by the microphone
  unless (listening || T.null text) $ do
    icon button "media-playback-stop-symbolic" "Stop reading"
    let tidy = icon button "audio-volume-high-symbolic" "Read aloud"
    thread <- forkFinally (readAloud (speech app) text) $ \result -> do
      me <- myThreadId
      ui $ readIORef (talking app) >>= \case
        Just (_, thread, _) | thread == me -> do
          writeIORef (talking app) Nothing
          tidy
          either (\e -> #setText (status app)
            ("Couldn't read it aloud: " <> T.take 300 (T.pack (displayException e)))) pure result
        _ -> pure ()
    writeIORef (talking app) (Just (source, thread, tidy))
