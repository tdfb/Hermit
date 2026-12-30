{-# LANGUAGE OverloadedStrings #-}

-- | What a theme file may and may not do.
module Main (main) where

import Control.Monad
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Text as T
import System.Exit

import Palette

base :: Palette
base = Palette "#21222c" "#282a36" "#343746" "#f8f8f2" "#9aa2c6" "#44475a" "#bd93f9" "#ff79c6" "#ffb86c"

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let parse = parseTheme [("Dracula", base)]
      check what ok = unless ok $ putStrLn ("FAILED: " <> what) >> modifyIORef failures (+ 1)
      got what bytes test = check what (either (const False) (test . snd) (parse bytes))
      refused what bytes = check what (either (const True) (const False) (parse bytes))
  got "two colours are enough" "{\"colors\":{\"bg\":\"#000000\",\"fg\":\"#fff\"}}" $ \p ->
    bg p == "#000000" && fg p == "#ffffff" && all valid (colourList p)
  got "building on a theme changes only what is named" "{\"base\":\"dracula\",\"colors\":{\"accent\":\"#112233\"}}" $ \p ->
    p == base { accent = "#112233" }
  got "opacity is mixed into the background" "{\"colors\":{\"bg\":\"#000000\",\"fg\":\"#ffffff\",\"border\":\"#ffffff80\"}}" $ \p ->
    border p == "#808080"
  got "a VS Code theme, with comments and trailing commas" (B.concat
    [ "// Monokai-like\n{ \"name\": \"x\", /* dark */ \"colors\": {"
    , "\"editor.background\": \"#272822\", \"editor.foreground\": \"#f8f8f2\","
    , "\"sideBar.background\": \"#1e1f1c\", \"focusBorder\": \"#99947c\", \"other\": null, },"
    , "\"tokenColors\": [ {\"scope\": \"entity.name.function\", \"settings\": {\"foreground\": \"#A6E22E\"}},"
    , "{\"scope\": [\"variable.parameter\"], \"settings\": {\"foreground\": \"#FD971F\"}}, ], }" ]) $ \p ->
    (bg p, side p, accent p, model p, notes p) == ("#272822", "#1e1f1c", "#99947c", "#a6e22e", "#fd971f")
  check "the name is read" (either (const False) ((== Just "My // theme") . fst)
    (parse "{\"name\":\"My // theme\",\"base\":\"Dracula\",\"colors\":{}}"))
  refused "not JSON" "body { color: red }"
  refused "CSS in place of a colour" "{\"base\":\"Dracula\",\"colors\":{\"bg\":\"#000; } * { background: url(x)\"}}"
  refused "a named or function colour" "{\"base\":\"Dracula\",\"colors\":{\"bg\":\"url(x)\"}}"
  refused "a misspelt colour name" "{\"base\":\"Dracula\",\"colors\":{\"background\":\"#000000\"}}"
  refused "no background" "{\"colors\":{\"fg\":\"#ffffff\"}}"
  refused "an unknown base" "{\"base\":\"Nord\",\"colors\":{}}"
  refused "not UTF-8" "\xff\xfe{}"
  got "what is saved reads back the same" (renderTheme "n" base) (== base)
  n <- readIORef failures
  if n == 0 then putStrLn "Theme checks passed." else exitFailure
  where
    colourList p = [side p, bg p, raised p, fg p, muted p, border p, accent p, model p, notes p]
    valid c = T.length c == 7 && T.head c == '#'
