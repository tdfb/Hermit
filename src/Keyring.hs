{-# LANGUAGE ForeignFunctionInterface #-}

-- | The login keyring (GNOME Keyring on Ubuntu), through libsecret. It talks
-- to a service on this computer over D-Bus, not over the network.
module Keyring (lookupSecret, storeSecret) where

import Control.Exception
import Control.Monad
import Foreign
import Foreign.C.String

foreign import ccall safe "hermit_keyring_lookup" c_lookup :: Ptr CString -> IO CString
foreign import ccall safe "hermit_keyring_store" c_store :: CString -> IO CString
foreign import ccall unsafe "g_free" c_free :: CString -> IO ()
foreign import ccall unsafe "secret_password_free" c_wipe :: CString -> IO ()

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
