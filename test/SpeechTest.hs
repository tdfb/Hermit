{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad
import qualified Data.Text as T
import System.Exit

import Speakable
import Speech (guessLanguage, pieces, heardWords)

main :: IO ()
main = do
  let checks =
        [ ( "the words are read and not the marks"
          , speakable "## Plan\n\n**Do** this 🎉, see [the page](https://a.example/x) at https://b.example\n\n```sh\nrm -r build\n```\n\n- one\n\n| a | b |\n|---|---|\n| 1 | 2 |"
            == "Plan\nDo this , see the page at\none\na, b\n1, 2\n" )
        , ( "Portuguese is told from English"
          , map guessLanguage ["Você não está com o que precisa?", "Is this what you wanted?"] == ["pt", "en"] )
        , ( "a short greeting is Portuguese too"
          , guessLanguage "Bom dia, tudo bem?" == "pt" )
        , ( "noises alone are silence"
          , all (T.null . heardWords) ["[Music]\n(coughs)", "(coughs)\n[Music]", " [BLANK_AUDIO] ", "[Music].", ""] )
        , ( "words among noises are kept"
          , all (\said -> heardWords said == said) ["[Music] hello [Music]", "(laughs) don't (laughs)", "open (the door", "7"] )
        , ( "long text is cut at sentences, the first piece short"
          , let cut = pieces 500 (T.replicate 100 "Primeira frase. ")
            in all ((<= 500) . T.length) cut && T.length (head cut) < 120
               && sum (map (T.count "Primeira") cut) == 100 )
        , ( "an endless sentence is cut at spaces"
          , let cut = pieces 500 (T.replicate 300 "word ")
            in all ((<= 500) . T.length) cut && sum (map (T.count "word") cut) == 300 )
        ]
  forM_ checks $ \(what, ok) -> putStrLn ((if ok then "ok      " else "FAILED  ") <> what)
  unless (all snd checks) exitFailure
