{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | Saved chats: one JSON file each in ~/.local/share/hermit/chats,
-- readable only by you. Nothing here touches the network.
module Store
  ( Chat (..), Entry (..), newChat, loadChats, saveChat, deleteChat
  ) where

import Control.Exception (IOException, handle)
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import System.Directory
import System.FilePath
import System.Posix.Files (setFileMode)

-- | One thing shown in the transcript.
data Entry
  = User Text
  | Reply Text Text  -- ^ model name, text
  | Note Text

data Chat = Chat
  { chatId :: Text          -- ^ also the file name
  , chatTitle :: Text
  , chatTime :: UTCTime     -- ^ last activity
  , chatHistory :: [Value]  -- ^ what the model is sent: finished exchanges only
  , chatLog :: [Entry]      -- ^ what you see
  }

instance ToJSON Entry where
  toJSON (User t) = object ["kind" .= ("user" :: Text), "text" .= t]
  toJSON (Reply m t) = object ["kind" .= ("reply" :: Text), "model" .= m, "text" .= t]
  toJSON (Note t) = object ["kind" .= ("note" :: Text), "text" .= t]

instance FromJSON Entry where
  parseJSON = withObject "entry" $ \o -> do
    kind <- o .: "kind"
    case kind :: Text of
      "user" -> User <$> o .: "text"
      "reply" -> Reply <$> o .: "model" <*> o .: "text"
      "note" -> Note <$> o .: "text"
      _ -> fail "unknown entry"

newChat :: IO Chat
newChat = do
  now <- getCurrentTime
  let ident = T.pack (formatTime defaultTimeLocale "%Y%m%d-%H%M%S-%q" now)
  pure (Chat ident "" now [] [])

chatDir :: IO FilePath
chatDir = getXdgDirectory XdgData ("hermit" </> "chats")

chatFile :: Text -> IO FilePath
chatFile ident = (</> T.unpack ident <.> "json") <$> chatDir

-- | Newest first. Files that can't be read are skipped, not deleted.
loadChats :: IO [Chat]
loadChats = handle (\(_ :: IOException) -> pure []) $ do
  dir <- chatDir
  exists <- doesDirectoryExist dir
  names <- if exists then listDirectory dir else pure []
  chats <- forM [ n | n <- names, takeExtension n == ".json" ] $ \name ->
    handle (\(_ :: IOException) -> pure Nothing) $ do
      bytes <- B.readFile (dir </> name)
      pure $ do
        v <- decodeStrict bytes
        parse (T.pack (takeBaseName name)) v
  pure (sortOn (Down . chatTime) (catMaybes chats))
  where
    parse ident v = case fromJSON v of
      Success (Saved title time history entries) -> Just (Chat ident title time history entries)
      Error _ -> Nothing

data Saved = Saved Text UTCTime [Value] [Entry]

instance FromJSON Saved where
  parseJSON = withObject "chat" $ \o ->
    Saved <$> o .: "title" <*> o .: "time" <*> o .: "history" <*> o .: "log"

-- | Written to a temporary file first, so a crash can't leave half a chat.
saveChat :: Chat -> IO ()
saveChat c = do
  dir <- chatDir
  createDirectoryIfMissing True dir
  setFileMode dir 0o700
  path <- chatFile (chatId c)
  let tmp = path <.> "tmp"
  BL.writeFile tmp $ encode $ object
    [ "title" .= chatTitle c, "time" .= chatTime c
    , "history" .= chatHistory c, "log" .= chatLog c ]
  setFileMode tmp 0o600
  renameFile tmp path

deleteChat :: Text -> IO ()
deleteChat ident = chatFile ident >>= \path -> doesFileExist path >>= (`when` removeFile path)
