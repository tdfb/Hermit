{-# LANGUAGE OverloadedStrings #-}

-- | How a web page is turned into text.
module Main (main) where

import Control.Monad
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit

import Net

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let reads' page wanted = do
        let got = T.strip (stripHtml page)
        unless (got == wanted) $ do
          putStrLn ("FAILED: " <> show page <> " reads as " <> show got <> ", not " <> show (wanted :: Text))
          modifyIORef failures (+ 1)
  reads' "<p>one<br>two</p><script>if (a < b) x()</script>three" "one two three"
  reads' "a < b and c > d" "a < b and c > d"
  reads' "&lt;b&gt; &quot;x&quot; it&#39;s" "<b> \"x\" it's"
  reads' "it&#x27;s &apos;here&apos; &#233;&#8212;&#XE9;" "it's 'here' é—é"
  reads' "&amp;lt; &amp;#39;" "&lt; &#39;"
  reads' "AT&T & co; &unknown; &#; &#x110000; &#99999999999999999999; 5&" "AT&T & co; &unknown; &#; &#x110000; &#99999999999999999999; 5&"
  total <- readIORef failures
  when (total > 0) exitFailure
  putStrLn "Web page checks passed."
