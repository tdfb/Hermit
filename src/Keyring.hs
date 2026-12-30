{-# LANGUAGE ForeignFunctionInterface #-}

-- | Where the chat key is kept: the login keyring through libsecret on Linux
-- (keyring.c), Credential Manager on Windows (keyring_win.c). Both are on this
-- computer; neither uses the network.
module Keyring (lookupSecret, storeSecret) where

import Control.Exception
import Control.Monad
import Foreign
import Foreign.C.String

foreign import ccall safe "hermit_keyring_lookup" c_lookup :: Ptr CString -> IO CString
foreign import ccall safe "hermit_keyring_store" c_store :: CString -> IO CString
foreign import ccall unsafe "hermit_free_message" c_free :: CString -> IO ()
foreign import ccall unsafe "hermit_wipe_secret" c_wipe :: CString -> IO ()

check :: CString -> IO ()
check message = unless (message == nullPtr) $ do
  text <- peekCString message `finally` c_free message
  ioError (userError ("login keyring: " ++ text))

-- | 'Nothing' if there is no key yet. Throws if the keyring can't be reached.
lookupSecret :: IO (Maybe String)
lookupSecret = alloca $ \out -> do
  poke out nullPtr
  c_lookup out >>= check
  found <- peek out
  if found == nullPtr
    then pure Nothing
    else Just <$> (peekCString found `finally` c_wipe found)

storeSecret :: String -> IO ()
storeSecret secret = withCString secret (c_store >=> check)
