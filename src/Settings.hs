{-# LANGUAGE ScopedTypeVariables #-}

-- | Small preferences in ~/.config/hermit, one file each. They are not
-- encrypted, so nothing from a chat belongs here.
module Settings (loadSetting, saveSetting) where

import Control.Exception (IOException, handle)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
import System.FilePath ((</>))

configDir :: IO FilePath
configDir = getXdgDirectory XdgConfig "hermit"

loadSetting :: FilePath -> IO (Maybe Text)
loadSetting name = handle missing $ do
  value <- T.strip <$> (configDir >>= TIO.readFile . (</> name))
  pure (if T.null value then Nothing else Just value)
  where missing (_ :: IOException) = pure Nothing

saveSetting :: FilePath -> Text -> IO ()
saveSetting name value = handle ignore $ do
  dir <- configDir
  createDirectoryIfMissing True dir
  TIO.writeFile (dir </> name) value
  where ignore (_ :: IOException) = pure ()
