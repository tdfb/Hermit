{-# LANGUAGE OverloadedStrings #-}

-- | Encryption for the saved chats. Your passphrase is stretched with Argon2id
-- and each file is sealed with ChaCha20-Poly1305, so it can't be read or
-- altered without the passphrase. The passphrase and key are never written.
module Vault
  ( Key, vaultExists, createVault, openVault, seal, unseal
  , dataDir, writePrivate
  ) where

import Control.Monad
import qualified Crypto.Cipher.ChaChaPoly1305 as AEAD
import Crypto.Error
import qualified Crypto.KDF.Argon2 as Argon2
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes, constEq, convert)
import qualified Data.ByteString as B
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import System.Directory
import System.FilePath
import System.Posix.Files (setFileMode)

newtype Key = Key ScrubbedBytes

magic :: B.ByteString
magic = "HERMITV1"  -- also fixes the settings in 'derive'

dataDir :: IO FilePath
dataDir = getXdgDirectory XdgData "hermit"

vaultFile :: IO FilePath
vaultFile = (</> "vault") <$> dataDir

-- | Replace a file in one step, in a folder only you can open.
writePrivate :: FilePath -> B.ByteString -> IO ()
writePrivate path bytes = do
  let dir = takeDirectory path
      tmp = path <.> "tmp"
  createDirectoryIfMissing True dir
  setFileMode dir 0o700
  B.writeFile tmp ""
  setFileMode tmp 0o600
  B.writeFile tmp bytes
  renameFile tmp path

-- | 64 MiB and 3 passes, to make each passphrase guess expensive.
derive :: Text -> B.ByteString -> IO Key
derive passphrase salt = do
  let options = Argon2.defaultOptions
        { Argon2.variant = Argon2.Argon2id, Argon2.memory = 65536
        , Argon2.iterations = 3, Argon2.parallelism = 1 }
  Key <$> throwCryptoErrorIO (Argon2.hash options (encodeUtf8 passphrase) salt 32)

vaultExists :: IO Bool
vaultExists = vaultFile >>= doesFileExist

-- | First run. Never replaces an existing vault.
createVault :: Text -> IO Key
createVault passphrase = do
  path <- vaultFile
  exists <- doesFileExist path
  when exists $ ioError (userError "a vault already exists")
  salt <- getRandomBytes 16
  key <- derive passphrase salt
  check <- seal key "vault" "hermit"
  dataDir >>= \dir -> createDirectoryIfMissing True dir >> setFileMode dir 0o700
  writePrivate path (magic <> salt <> check)
  pure key

-- | 'Nothing' means the passphrase is wrong.
openVault :: Text -> IO (Maybe Key)
openVault passphrase = do
  bytes <- vaultFile >>= B.readFile
  let (header, rest) = B.splitAt (B.length magic) bytes
      (salt, check) = B.splitAt 16 rest
  unless (header == magic && B.length salt == 16) $
    ioError (userError "the vault file is damaged")
  key <- derive passphrase salt
  pure (key <$ unseal key "vault" check)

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
