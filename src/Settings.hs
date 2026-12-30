{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | Small preferences in ~/.config/hermit (%APPDATA%\hermit on Windows), one
-- UTF-8 file each. They are not encrypted, so nothing from a chat belongs here.
module Settings (configDir, loadSetting, saveSetting) where

import Control.Exception (IOException, handle)
import qualified Data.ByteString as B
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory
import System.FilePath ((</>))

configDir :: IO FilePath
configDir = getXdgDirectory XdgConfig "hermit"

loadSetting :: FilePath -> IO (Maybe Text)
loadSetting name = handle missing $ do
  bytes <- configDir >>= B.readFile . (</> name)
  -- Some Windows editors begin a file with a byte order mark.
  let text = decodeUtf8With lenientDecode bytes
      value = T.strip (fromMaybe text (T.stripPrefix "\xFEFF" text))
  pure (if T.null value then Nothing else Just value)
  where missing (_ :: IOException) = pure Nothing

saveSetting :: FilePath -> Text -> IO ()
saveSetting name value = handle ignore $ do
  dir <- configDir
  createDirectoryIfMissing True dir
  B.writeFile (dir </> name) (encodeUtf8 value)
  where ignore (_ :: IOException) = pure ()
