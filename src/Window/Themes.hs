{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | The theme list at the bottom of the sidebar.
module Window.Themes (themePicker) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified GI.Gtk as Gtk

import Theme

-- | Fill the theme list, apply the saved one, and let a file be added.
themePicker :: Themer -> Gtk.ComboBoxText -> Gtk.Window -> (Text -> IO ()) -> IO ()
themePicker themer box win say = do
  shown <- loadTheme >>= newIORef
  let addItem = "Add custom\8230"
      fill wanted = do
        names <- themeNames themer
        let index = fromMaybe 0 (elemIndex wanted names)
        #removeAll box
        forM_ (names ++ [addItem]) (#appendText box)
        #setActive box (fromIntegral index)
      pick = do
        dialog <- Gtk.fileChooserNativeNew (Just "Add a theme from a JSON file")
          (Just win) Gtk.FileChooserActionOpen (Just "Add") (Just "Cancel")
        filter' <- new Gtk.FileFilter []
        #setName filter' (Just "Theme files (JSON)")
        forM_ ["*.json", "*.jsonc"] (#addPattern filter')
        #addFilter dialog filter'
        answer <- Gtk.nativeDialogRun dialog
        chosen <- if answer == fromIntegral (fromEnum Gtk.ResponseTypeAccept)
                    then Gtk.fileChooserGetFilename dialog else pure Nothing
        Gtk.nativeDialogDestroy dialog
        previous <- readIORef shown
        case chosen of
          Nothing -> fill previous
          Just path -> addTheme themer path >>= \result -> case result of
            Left problem -> say ("That theme wasn't added: " <> problem <> ".") >> fill previous
            Right name -> say "" >> fill name
  _ <- on box #changed $ #getActiveText box >>= mapM_ (\name ->
         if name == addItem then pick else do
           writeIORef shown name
           applyTheme themer name
           saveTheme name)
  readIORef shown >>= fill
