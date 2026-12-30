{-# LANGUAGE CPP, OverloadedStrings #-}

-- | Encryption for the saved chats. Each file is sealed with ChaCha20-Poly1305
-- under a random key kept in your login keyring, so there is nothing to type and
-- the key is never written into Hermit's own files.
module Vault
  ( Key, openKey, seal, unseal, dataDir, writePrivate
  , hasPassphraseVault, openPassphraseVault, removePassphraseVault
  ) where

import Control.Exception
import Control.Monad
import qualified Crypto.Cipher.ChaChaPoly1305 as AEAD
import Crypto.Error
import qualified Crypto.KDF.Argon2 as Argon2
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes, constEq, convert)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.ByteArray.Encoding
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import System.Directory
import System.FilePath
import System.IO.Error
#ifndef mingw32_HOST_OS
import System.Posix.Files (setFileMode)
#endif

import Keyring

newtype Key = Key ScrubbedBytes

dataDir :: IO FilePath
dataDir = getXdgDirectory XdgData "hermit"

-- | Replace a file in one step, in a folder only you can open.
writePrivate :: FilePath -> B.ByteString -> IO ()
writePrivate path bytes = do
  let dir = takeDirectory path
      tmp = path <.> "tmp"
  createDirectoryIfMissing True dir
  ownerOnly 0o700 dir
  B.writeFile tmp ""
  ownerOnly 0o600 tmp
  B.writeFile tmp bytes
  renameFile tmp path

-- | Close a file or folder to other users. On Windows the user profile, where
-- these live, is already closed to them.
ownerOnly :: Int -> FilePath -> IO ()
#ifdef mingw32_HOST_OS
ownerOnly _ _ = pure ()
#else
ownerOnly mode path = setFileMode path (fromIntegral mode)
#endif

-- | Lets a later run confirm that the keyring still holds the same key.
checkFile :: IO FilePath
checkFile = (</> "keycheck") <$> dataDir

-- | Fetch the key, creating it on first run. A new key is never made while a
-- check file exists, because that would strand the chats sealed with the old one.
openKey :: IO (Either Text Key)
openKey = handle (pure . Left . describe) $ do
  path <- checkFile
  used <- doesFileExist path
  stored <- lookupSecret
  case stored of
    Just secret -> case decodeKey secret of
      Nothing -> pure (Left "The key in your login keyring is damaged.")
      Just key
        | used -> do
            check <- B.readFile path
            pure $ maybe (Left wrongKey) (const (Right key)) (unseal key "keycheck" check)
        | otherwise -> Right key <$ mark path key
    Nothing
      | used -> pure (Left (wrongKey <> " If the keyring is locked, unlock it and open Hermit again."))
      | otherwise -> do
          bytes <- getRandomBytes 32 :: IO B.ByteString
          let secret = BC.unpack (convertToBase Base16 bytes)
          storeSecret secret
          again <- lookupSecret
          unless (again == Just secret) $
            ioError (userError "the login keyring did not keep the key")
          let key = Key (convert bytes)
          Right key <$ mark path key
  where
    describe :: IOException -> Text
    describe e
      | isUserError e = "Hermit can't open your chats. " <> T.pack (ioeGetErrorString e)
      | otherwise = "Hermit can't open your chats. " <> T.pack (displayException e)
    wrongKey = "Your login keyring doesn't have the key for your saved chats."
    mark path key = seal key "keycheck" "hermit" >>= writePrivate path
    decodeKey secret = case convertFromBase Base16 (BC.pack secret) :: Either String B.ByteString of
      Right bytes | B.length bytes == 32 -> Just (Key (convert bytes))
      _ -> Nothing

---------------------------------------------------------------- old passphrase

-- The previous build derived the key from a passphrase. This is only kept to
-- move those chats across, once.

passphraseFile :: IO FilePath
passphraseFile = (</> "vault") <$> dataDir

hasPassphraseVault :: IO Bool
hasPassphraseVault = passphraseFile >>= doesFileExist

removePassphraseVault :: IO ()
removePassphraseVault = passphraseFile >>= removeFile

-- | 'Nothing' means the passphrase is wrong.
openPassphraseVault :: Text -> IO (Maybe Key)
openPassphraseVault passphrase = do
  bytes <- passphraseFile >>= B.readFile
  let (header, rest) = B.splitAt 8 bytes
      (salt, check) = B.splitAt 16 rest
      options = Argon2.defaultOptions
        { Argon2.variant = Argon2.Argon2id, Argon2.memory = 65536
        , Argon2.iterations = 3, Argon2.parallelism = 1 }
  unless (header == "HERMITV1" && B.length salt == 16) $
    ioError (userError "the old passphrase file is damaged")
  key <- Key <$> throwCryptoErrorIO (Argon2.hash options (encodeUtf8 passphrase) salt 32)
  pure (key <$ unseal key "vault" check)

---------------------------------------------------------------- sealing

cipher :: Key -> B.ByteString -> B.ByteString -> CryptoFailable AEAD.State
cipher (Key key) nonce context = do
  n <- AEAD.nonce12 nonce
  AEAD.finalizeAAD . AEAD.appendAAD context <$> AEAD.initialize key n

-- | Output is nonce, ciphertext, tag. The context ties it to one file.
seal :: Key -> B.ByteString -> B.ByteString -> IO B.ByteString
seal key context plain = do
  nonce <- getRandomBytes 12
  state <- throwCryptoErrorIO (cipher key nonce context)
  let (sealed, final) = AEAD.encrypt plain state
  pure (nonce <> sealed <> convert (AEAD.finalize final))

unseal :: Key -> B.ByteString -> B.ByteString -> Maybe B.ByteString
unseal key context bytes = do
  guard (B.length bytes >= 28)
  let (nonce, rest) = B.splitAt 12 bytes
      (sealed, tag) = B.splitAt (B.length rest - 16) rest
  state <- maybeCryptoError (cipher key nonce context)
  let (plain, final) = AEAD.decrypt sealed state
  guard (constEq tag (AEAD.finalize final))
  pure plain
