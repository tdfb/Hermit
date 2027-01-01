{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | The look of the window. Layout rules are shared; a theme only sets colours.
-- To add a built-in theme, add a line to 'themes'. Added ones are kept as files
-- in the @themes@ folder beside the other preferences.
module Theme (Themer (..), newThemer, loadTheme, saveTheme) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as B
import Data.Char (isAlphaNum, isControl)
import Data.IORef
import Data.List (isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk
import System.Directory
import System.FilePath (takeBaseName, (</>))
import System.IO

import Folder (isFile)
import Palette
import Settings

themes :: [(Text, Maybe Palette)]
themes =
  --                    sidebar   main      boxes     text      dim text  borders   accent    model     notes
  [ ("System",  Nothing)
  , ("Dracula", Just $ Palette "#21222c" "#282a36" "#343746" "#f8f8f2" "#9aa2c6" "#44475a" "#bd93f9" "#ff79c6" "#ffb86c")
    -- Monokai, using the values from VS Code's monokai-color-theme.json
  , ("Julia",   Just $ Palette "#1e1f1c" "#272822" "#3e3d32" "#f8f8f2" "#a5a28f" "#414339" "#99947c" "#a6e22e" "#fd971f")
  ]

rule :: Text -> [Text] -> Text
rule selector props = selector <> " { " <> T.intercalate "; " props <> "; }"

colours :: Maybe Palette -> [Text]
colours chosen =
  [ "@define-color hm_" <> name <> " " <> value <> ";" | (name, value) <- values chosen ]
  where
    names = ["side", "bg", "raised", "fg", "muted", "border", "accent", "model", "notes"]
    values (Just p) = zip names (map ($ p) [side, bg, raised, fg, muted, border, accent, model, notes])
    values Nothing = zip names  -- follow the desktop's GTK theme
      [ "shade(@theme_bg_color, 0.95)", "@theme_base_color", "shade(@theme_base_color, 0.95)"
      , "@theme_text_color", "alpha(@theme_text_color, 0.6)", "@borders"
      , "@theme_selected_bg_color", "@theme_text_color", "#c0621c" ]

layout :: [Text]
layout =
  [ rule "window, dialog" ["background-color: @hm_bg", "color: @hm_fg"]
  , rule "#sidebar" ["background-color: @hm_side", "padding: 8px"]
  , rule "#sidebar list, #sidebar list row, #sidebar viewport, #sidebar scrolledwindow"
      ["background-color: transparent", "border: none"]
  , rule "#sidebar list row" ["border-radius: 8px", "padding: 0 2px 0 8px", "color: @hm_fg"]
  , rule "#sidebar list row.chat:hover, #sidebar list row.chat:selected"
      ["background-color: @hm_raised", "color: @hm_fg"]
  , rule "#sidebar list row.chat button" ["opacity: 0.45"]
  , rule "#sidebar list row.chat:hover button" ["opacity: 1"]
  , rule "#brand" ["font-weight: bold"]
  , rule "#newchat image" ["margin-right: 8px"]
  , rule ".group" ["color: @hm_muted", "font-size: 85%", "padding: 10px 0 2px 0"]
  , rule "button.flat" ["background: none", "border: none", "box-shadow: none", "border-radius: 8px", "color: @hm_fg"]
  , rule "button.flat:hover" ["background-color: @hm_raised"]
  , rule "button.flat:focus" ["outline: 1px solid @hm_accent"]
  , rule "button.flat:disabled image" ["opacity: 0.35"]
  , rule "entry" ["border-radius: 8px", "background-image: none", "background-color: @hm_raised", "color: @hm_fg", "border-color: @hm_border", "box-shadow: none", "caret-color: @hm_fg"]
  , rule "#top combobox button" ["background: none", "border: none", "box-shadow: none", "font-size: 110%", "color: @hm_fg"]
  , rule "#composer" ["background-color: @hm_raised", "border: 1px solid @hm_border", "border-radius: 24px", "padding: 10px 12px 8px 16px"]
  , rule "#composer textview, #composer textview text, #composer scrolledwindow"
      ["background-color: transparent", "color: @hm_fg", "border: none", "caret-color: @hm_fg"]
  , rule "#placeholder" ["color: @hm_muted"]
  , rule "#send" ["background-image: none", "background-color: @hm_fg", "color: @hm_bg", "border: none", "border-radius: 99px", "min-width: 32px", "min-height: 32px", "padding: 0", "box-shadow: none", "text-shadow: none"]
  , rule "#send image" ["color: @hm_bg", "-gtk-icon-shadow: none"]
  , rule "#send:hover" ["background-color: @hm_accent"]
  , rule "#welcome" ["font-size: 200%", "font-weight: bold"]
  , rule ".bubble" ["background-color: @hm_raised", "border-radius: 18px", "padding: 9px 16px"]
  , rule ".model" ["font-weight: bold", "color: @hm_model"]
  , rule ".note" ["color: @hm_notes", "font-size: 90%"]
  , rule ".thought" ["color: @hm_muted", "font-size: 90%"]
  , rule ".thought label" ["color: @hm_muted"]
  , rule "#status" ["color: @hm_muted", "font-size: 90%"]
  , rule "#location" ["color: @hm_muted", "font-size: 90%"]
  , rule ".folderchip" ["background-color: @hm_raised", "border: 1px solid @hm_border", "border-radius: 10px", "padding: 2px 4px 2px 10px"]
  , rule ".code" ["background-color: @hm_side", "border: 1px solid @hm_border", "border-radius: 10px", "padding: 4px 12px 8px 12px"]
  , rule ".codelang" ["color: @hm_muted", "font-size: 85%"]
  , rule ".codetext" ["font-family: monospace"]
  , rule ".code scrolledwindow" ["border: none"]
  , rule ".quote" ["border-left: 3px solid @hm_border", "padding-left: 10px", "color: @hm_muted"]
  , rule "popover.replyto, popover.note-popup" ["background-color: @hm_raised", "border: 1px solid @hm_border", "border-radius: 10px", "padding: 2px"]
  , rule "popover.replyto button, popover.replyto label, popover.note-popup label" ["color: @hm_fg", "text-shadow: none"]
  , rule "label selection, textview text selection, entry selection"
      ["background-color: @hm_accent", "color: @hm_bg"]
  ]

-- Widgets the desktop theme would otherwise paint in its own colours.
overrides :: [Text]
overrides =
  [ rule "label" ["color: inherit"]
  , rule "tooltip" ["background-color: @hm_side", "color: @hm_fg"]
  , rule "tooltip *" ["color: @hm_fg", "text-shadow: none"]
  , rule "#sidebar combobox button, dialog button, dialog scrolledwindow, dialog textview text"
      ["background-image: none", "background-color: @hm_raised", "color: @hm_fg", "border-color: @hm_border", "box-shadow: none", "text-shadow: none"]
  , rule "dialog button:focus, entry:focus" ["border-color: @hm_accent"]
  , rule "menu, menu > arrow, menuitem, treeview.view" ["background-color: @hm_raised", "color: @hm_fg", "border-color: @hm_border"]
  , rule "menuitem:hover, treeview.view:selected" ["background-color: @hm_border"]
  , rule "placessidebar, placessidebar list, placessidebar viewport, filechooser #pathbarbox"
      ["background-color: @hm_side", "color: @hm_fg"]
  , rule "scrollbar" ["background-color: transparent", "border: none"]
  , rule "scrollbar slider" ["background-color: @hm_border"]
  ]

data Themer = Themer
  { applyTheme :: Text -> IO ()
  , themeNames :: IO [Text]
  , addTheme :: FilePath -> IO (Either Text Text)  -- ^ a theme file; gives its name, or what is wrong
  }

newThemer :: IO Themer
newThemer = do
  provider <- Gtk.cssProviderNew
  Gdk.screenGetDefault >>= mapM_ (\screen ->
    Gtk.styleContextAddProviderForScreen screen provider
      (fromIntegral Gtk.STYLE_PROVIDER_PRIORITY_APPLICATION))
  added <- loadAdded >>= newIORef
  let apply name = do
        mine <- readIORef added
        let chosen = fromMaybe Nothing
                       (lookup name (themes ++ [ (n, Just p) | (_, n, p) <- mine ]))
        Gtk.cssProviderLoadFromData provider $ encodeUtf8 $ T.unlines $
          colours chosen ++ layout ++ maybe [] (const overrides) chosen
      names = (\mine -> map fst themes ++ [ n | (_, n, _) <- mine ]) <$> readIORef added
      add path = readTheme path >>= \result -> case result of
        Left problem -> pure (Left problem)
        Right (given, palette) -> do
          let name = tidy (fromMaybe (T.pack (takeBaseName path)) given)
              file = fileFor name
          saved <- try (do
            dir <- themeDir
            createDirectoryIfMissing True dir
            B.writeFile (dir </> file) (renderTheme name palette))
          case saved of
            Left (_ :: IOException) -> pure (Left "it couldn't be saved")
            Right () -> do
              modifyIORef added (\old -> filter (\(f, _, _) -> f /= file) old ++ [(file, name, palette)])
              pure (Right name)
  pure (Themer apply names add)

builtIn :: [(Text, Palette)]
builtIn = [ (name, p) | (name, Just p) <- themes ]

themeDir :: IO FilePath
themeDir = (</> "themes") <$> configDir

-- | A name that can't be taken for a built-in theme.
tidy :: Text -> Text
tidy raw
  | T.null short = "Custom"
  | T.toLower short `elem` map (T.toLower . fst) themes = short <> " (custom)"
  | otherwise = short
  where short = T.strip (T.take 40 (T.strip (T.filter (not . isControl) raw)))

fileFor :: Text -> FilePath
fileFor name = "theme-" <> T.unpack (T.toLower (T.map safe name)) <> ".json"
  where safe c = if isAlphaNum c || c == '-' then c else '_'

readTheme :: FilePath -> IO (Either Text (Maybe Text, Palette))
readTheme path = do
  plain <- isFile path
  if not plain then pure (Left "it isn't a file") else do
    result <- try (withBinaryFile path ReadMode (\h -> B.hGet h (limit + 1)))
    pure $ case result of
      Left (_ :: IOException) -> Left "it couldn't be read"
      Right bytes
        | B.length bytes > limit -> Left "it is too big for a theme"
        | otherwise -> parseTheme builtIn bytes
  where limit = 1000000

loadAdded :: IO [(FilePath, Text, Palette)]
loadAdded = do
  dir <- themeDir
  found <- either (const [] . (id :: IOException -> IOException)) id <$> try (listDirectory dir)
  concat <$> mapM (\file -> do
    result <- readTheme (dir </> file)
    pure [ (file, tidy name, palette) | Right (Just name, palette) <- [result] ])
    (sort (filter (".json" `isSuffixOf`) found))

loadTheme :: IO Text
loadTheme = fromMaybe "System" <$> loadSetting "theme"

saveTheme :: Text -> IO ()
saveTheme = saveSetting "theme"
