{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | Saved chats: one encrypted file each in ~/.local/share/hermit/chats.
-- Nothing here touches the network.
module Store
  ( Chat (..), Entry (..), newChat, loadChats, saveChat, deleteChat, rekey, rewind
  , modelTitle
  ) where

import Control.Exception (IOException, handle)
import Control.Monad
import Data.Aeson hiding (Key)
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.Char (isDigit)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Maybe (catMaybes, isJust)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time
import System.Directory
import System.FilePath

import Vault

-- | A model's name as shown. llama-server calls a model by its file's path, so
-- @/path/to/Name-00001-of-00005.gguf@ reads as @Name@. Other names are left
-- alone, and the server is always sent the name it gave.
modelTitle :: Text -> Text
modelTitle model
  | ".gguf" `T.isSuffixOf` T.toLower model && not (T.null name) = name
  | otherwise = model
  where
    name = unsharded (T.dropEnd 5 (T.takeWhileEnd (\c -> c /= '/' && c /= '\\') model))
    -- a model split into parts ends in -00001-of-00005
    unsharded file =
      let (front, total) = T.breakOnEnd "-of-" file
          (kept, part) = T.breakOnEnd "-" (T.dropEnd 4 front)
      in if number total && number part && not (T.null kept) then T.dropEnd 1 kept else file
    number t = not (T.null t) && T.all isDigit t

-- | One thing shown in the transcript.
data Entry
  -- | Your message, and how long 'chatHistory' was before it was sent, which
  -- is where to cut to take it back. Unknown for chats from older builds.
  = User Text (Maybe Int)
  | Reply Text Text Text  -- ^ model name, its thinking, its answer
  | Note Text

data Chat = Chat
  { chatId :: Text          -- ^ also the file name
  , chatTitle :: Text
  , chatTime :: UTCTime     -- ^ last activity
  , chatHistory :: [Value]  -- ^ what the model is sent: finished exchanges only
  , chatLog :: [Entry]      -- ^ what you see
  , chatTemporary :: Bool   -- ^ never written to disk
  , chatFolder :: Maybe FilePath  -- ^ the model may read files in it
  }

instance ToJSON Entry where
  toJSON (User t base) = object ["kind" .= ("user" :: Text), "text" .= t, "base" .= base]
  toJSON (Reply m thought t) =
    object ["kind" .= ("reply" :: Text), "model" .= m, "thought" .= thought, "text" .= t]
  toJSON (Note t) = object ["kind" .= ("note" :: Text), "text" .= t]

instance FromJSON Entry where
  parseJSON = withObject "entry" $ \o -> do
    kind <- o .: "kind"
    case kind :: Text of
      "user" -> User <$> o .: "text" <*> o .:? "base"
      "reply" -> Reply <$> o .: "model" <*> o .:? "thought" .!= "" <*> o .: "text"
      "note" -> Note <$> o .: "text"
      _ -> fail "unknown entry"

newChat :: IO Chat
newChat = do
  now <- getCurrentTime
  let ident = T.pack (formatTime defaultTimeLocale "%Y%m%d-%H%M%S-%q" now)
  pure (Chat ident "" now [] [] False Nothing)

magic :: B.ByteString
magic = "HERMITC1"

context :: Text -> B.ByteString
context ident = "chat:" <> encodeUtf8 ident

chatDir :: IO FilePath
chatDir = (</> "chats") <$> dataDir

chatFile :: Text -> IO FilePath
chatFile ident = (</> T.unpack ident <.> "chat") <$> chatDir

decodeChat :: Text -> B.ByteString -> Maybe Chat
decodeChat ident bytes = do
  v <- decodeStrict bytes
  case fromJSON v of
    Success (Saved title time history entries folder) -> Just (Chat ident title time history entries False folder)
    Error _ -> Nothing

readChat :: Key -> Text -> IO (Maybe Chat)
readChat key ident = handle (\(_ :: IOException) -> pure Nothing) $ do
  (header, body) <- B.splitAt (B.length magic) <$> (chatFile ident >>= B.readFile)
  pure $ do
    guard (header == magic)
    unseal key (context ident) body >>= decodeChat ident

-- | Returns the chats, newest first, and how many files couldn't be opened.
-- Those are left alone.
loadChats :: Key -> IO ([Chat], Int)
loadChats key = handle (\(_ :: IOException) -> pure ([], 0)) $ do
  dir <- chatDir
  exists <- doesDirectoryExist dir
  when exists $ encryptOldChats key dir
  names <- if exists then listDirectory dir else pure []
  chats <- forM [ n | n <- names, takeExtension n `elem` [".chat", ".json"] ] $ \name ->
    if takeExtension name == ".chat"
      then readChat key (T.pack (takeBaseName name))
      else pure Nothing  -- an old file that couldn't be converted
  let good = catMaybes chats
  pure (sortOn (Down . chatTime) good, length chats - length good)

-- | Re-encrypt chats from one key to another. Files the old key can't open are
-- left as they are.
rekey :: Key -> Key -> IO ()
rekey old new = do
  dir <- chatDir
  exists <- doesDirectoryExist dir
  names <- if exists then listDirectory dir else pure []
  forM_ [ T.pack (takeBaseName n) | n <- names, takeExtension n == ".chat" ] $ \ident ->
    readChat old ident >>= mapM_ (\chat -> do
      saveChat new chat
      copy <- readChat new ident
      unless (isJust copy) $ ioError (userError "a chat could not be re-encrypted"))

-- | Earlier builds saved plain JSON. Encrypt those, and remove each original
-- only once its encrypted copy has been read back.
encryptOldChats :: Key -> FilePath -> IO ()
encryptOldChats key dir = do
  names <- listDirectory dir
  forM_ names $ \name -> handle (\(_ :: IOException) -> pure ()) $ do
    let path = dir </> name
        ident = T.pack (takeBaseName name)
    when (".json.tmp" == takeExtensions name) $ removeFile path
    when (takeExtension name == ".json") $ do
      old <- decodeChat ident <$> B.readFile path
      forM_ old $ \chat -> do
        saveChat key chat
        copy <- readChat key ident
        when (isJust copy) $ removeFile path

data Saved = Saved Text UTCTime [Value] [Entry] (Maybe FilePath)

instance FromJSON Saved where
  parseJSON = withObject "chat" $ \o ->
    Saved <$> o .: "title" <*> o .: "time" <*> o .: "history" <*> o .: "log" <*> o .:? "folder"

saveChat :: Key -> Chat -> IO ()
saveChat key c = unless (chatTemporary c) $ do
  path <- chatFile (chatId c)
  sealed <- seal key (context (chatId c)) $ BL.toStrict $ encode $ object
    [ "title" .= chatTitle c, "time" .= chatTime c
    , "history" .= chatHistory c, "log" .= chatLog c, "folder" .= chatFolder c ]
  writePrivate path (magic <> sealed)

deleteChat :: Text -> IO ()
deleteChat ident = chatFile ident >>= \path -> doesFileExist path >>= (`when` removeFile path)

-- | The chat as it was before your last message, and that message.
rewind :: Chat -> Maybe (Chat, Text)
rewind c = case break isUser (reverse (chatLog c)) of
  (after, User text base : before) ->
    let history = maybe (guessed after text) (`take` chatHistory c) base
    in Just (c { chatLog = reverse before, chatHistory = history }, text)
  _ -> Nothing
  where
    isUser (User _ _) = True
    isUser _ = False
    -- For older chats: drop the last exchange from the history only if it
    -- clearly got there.
    guessed after text = case break (isRole "user") (reverse (chatHistory c)) of
      (_, asked : earlier)
        | field "content" asked == Just text
        , any isReply after, not (any failed after) -> reverse earlier
      _ -> chatHistory c
    isReply (Reply _ _ _) = True
    isReply _ = False
    failed (Note n) = any (`T.isPrefixOf` n) ["Stopped.", "Error:", "Server error:"]
    failed _ = False
    isRole r v = field "role" v == Just r
    field :: Aeson.Key -> Value -> Maybe Text
    field name = parseMaybe (withObject "message" (.: name))
