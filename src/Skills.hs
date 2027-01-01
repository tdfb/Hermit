{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | Your own instruction files for particular jobs, in ~/.config/hermit/skills:
-- either name.md, or a folder called name with a SKILL.md in it.
module Skills (Skill (..), listSkills, readSkill) where

import Control.Exception (IOException, handle)
import Control.Monad
import qualified Data.ByteString as B
import Data.List (sort)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory
import System.FilePath

data Skill = Skill { skillName :: Text, skillAbout :: Text, skillFile :: FilePath }

limit :: Int
limit = 32 * 1024

contents :: FilePath -> IO Text
contents path = handle (\(_ :: IOException) -> pure "") $
  T.filter (/= '\0') . decodeUtf8With lenientDecode . B.take limit <$> B.readFile path

listSkills :: FilePath -> IO [Skill]
listSkills dir = handle (\(_ :: IOException) -> pure []) $ do
  there <- doesDirectoryExist dir
  names <- if there then sort <$> listDirectory dir else pure []
  found <- forM names $ \name -> do
    let path = dir </> name
    folder <- doesDirectoryExist path
    let file = if folder then path </> "SKILL.md" else path
    wanted <- if folder then doesFileExist file else pure (takeExtension name == ".md")
    if not wanted then pure Nothing else do
      text <- contents file
      pure (Just (Skill (T.pack (if folder then name else dropExtension name)) (describe text) file))
  pure (take 50 (catMaybes found))
  where
    -- a "description:" line, or else the first line that says something
    describe text =
      let ls = map T.strip (T.lines text)
          named = [ T.strip d | l <- take 10 ls, Just d <- [T.stripPrefix "description:" l] ]
          plain = [ l | l <- ls, not (T.null l), l /= "---", not ("#" `T.isPrefixOf` l), not ("name:" `T.isPrefixOf` l) ]
      in T.take 200 (fromMaybe "" (listToMaybe (named ++ plain)))

readSkill :: Skill -> IO Text
readSkill = contents . skillFile
