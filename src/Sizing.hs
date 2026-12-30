{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}

-- | Text size and window size, both kept for the next launch.
module Sizing (newTextSizer, rememberSize) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Int (Int32)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified GI.Gtk as Gtk
import Text.Read (readMaybe)

import Settings

-- | Percentages of the desktop's own text size.
sizes :: [Int]
sizes = [80, 90, 100, 110, 125, 150, 175, 200]

-- | Apply the saved text size. The function returned makes it larger (1),
-- smaller (-1) or normal again (0).
newTextSizer :: IO (Int -> IO ())
newTextSizer = Gtk.settingsGetDefault >>= \found -> case found of
  Nothing -> pure (\_ -> pure ())
  Just settings -> do
    dpi <- get settings #gtkXftDpi
    let base = if dpi > 0 then dpi else 96 * 1024  -- GTK counts in 1024ths
        apply percent = set settings [#gtkXftDpi := base * fromIntegral percent `div` 100]
    saved <- (>>= readMaybe . T.unpack) <$> loadSetting "text-size"
    now <- newIORef (fromMaybe 100 (saved >>= \n -> if n `elem` sizes then Just n else Nothing))
    readIORef now >>= \n -> when (n /= 100) (apply n)
    pure $ \direction -> do
      old <- readIORef now
      let new' = case compare direction 0 of
            GT -> head (filter (> old) sizes ++ [old])
            LT -> last (old : filter (< old) sizes)
            EQ -> 100
      writeIORef now new'
      apply new'
      saveSetting "text-size" (T.pack (show new'))

-- | Open the window as large as it was last time, and note its size on closing.
-- Call before the window is shown.
rememberSize :: Gtk.Window -> IO ()
rememberSize win = do
  saved <- (>>= readMaybe . T.unpack) <$> loadSetting "window"
  let (width, height, full) = case saved :: Maybe (Int32, Int32, Bool) of
        Just (w, h, m) | w >= 400, h >= 300, w <= 10000, h <= 10000 -> (w, h, m)
        _ -> (1040, 680, False)
  set win [#defaultWidth := width, #defaultHeight := height]
  when full $ #maximize win
  -- While maximized, keep the size to go back to.
  size <- newIORef (width, height)
  maximized <- newIORef full
  _ <- on win #sizeAllocate $ \_ -> do
    now <- get win #isMaximized
    writeIORef maximized now
    unless now $ #getSize win >>= writeIORef size
  _ <- on win #destroy $ do
    (w, h) <- readIORef size
    m <- readIORef maximized
    saveSetting "window" (T.pack (show (w, h, m)))
  pure ()
