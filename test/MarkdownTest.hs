{-# LANGUAGE OverloadedStrings #-}

-- | Checks how your messages are split and quoted. Run with `make test`.
module Main (main) where

import Control.Monad
import Data.IORef
import qualified Data.Text as T
import System.Exit

import Diff (inOrder)
import Markdown

main :: IO ()
main = do
  failed <- newIORef (0 :: Int)
  let got name ok = do
        putStrLn ((if ok then "ok      " else "FAILED  ") ++ name)
        unless ok $ modifyIORef failed (+ 1)
      -- code that is quoted must come back out as one block, unchanged
      whole code = case pieces (quotation True code) of
        [Fenced "" inside] -> inside == code
        _ -> False
      fenced text language inside = case pieces text of
        [Fenced l i] -> (l, i) == (language, inside)
        _ -> False

  got "quoted code comes back whole" (whole "x = 1\n  y")
  got "code with a ``` line comes back whole" (whole "```\ncode\n```")
  got "code with ``` and ~~~~ lines comes back whole" (whole "```\n~~~~\nx")
  got "code with longer tilde lines comes back whole" (whole "```\n~~~~~~\n ~~~~\nx")
  got "a ~~~ block may have a backtick after it" (fenced "~~~a`b\nhi\n~~~" "a`b" "hi")
  got "a ``` line with a backtick after it is not a block"
    (case pieces "``` a`b" of [Plain _] -> True; _ -> False)
  got "a quotation comes back as one"
    (case pieces (quotation False "one\n\ntwo") of [Quote q] -> q == T.pack "one\n\ntwo"; _ -> False)

  got "a direction override is shown by its number" (inOrder "a\x202E\&b\x2069" == "a\\u{202e}b\\u{2069}")
  got "an emoji joiner is left alone" (inOrder "\x1F469\x200D\x1F4BB" == "\x1F469\x200D\x1F4BB")

  n <- readIORef failed
  if n == 0 then putStrLn "Markdown checks passed." else exitFailure
