{-# LANGUAGE OverloadedStrings #-}

-- | Checks what gets cut, and what doesn't, when the context fills up.
module Main (main) where

import Control.Monad
import Data.Maybe (catMaybes)
import Data.Aeson
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import System.Exit

import Room

say :: Text -> Text -> Value
say who what = object ["role" .= who, "content" .= what]

result :: Text -> Text -> Value
result ident what = object ["role" .= ("tool" :: Text), "tool_call_id" .= ident, "content" .= what]

main :: IO ()
main = do
  let big = T.replicate 100 "SECRET "
      -- one answered call, then one whose result the model has not seen yet
      chat = [ say "user" big, say "assistant" "calling", result "1" big, say "assistant" "done"
             , say "user" "again", say "assistant" "calling", result "2" big ]
      dropped = dropOld chat
      long = "start" <> T.replicate 5000 "é" <> "end"
      cut = fit 1000 long
      plain = recap False [] "the gist"
      filed = recap True ["a.hs, all of it"] "the gist"
      -- a summary, its answer, then a message handed in after them
      after = recap False [] "the gist" ++
        [ object ["role" .= ("assistant" :: Text), "content" .= ("on it" :: Text)]
        , object ["role" .= ("user" :: Text), "content" .= ("and this" :: Text)] ]
      expect what ok = if ok then Nothing else Just what
      failures = catMaybes
        [ expect "an old result was kept" (dropped !! 2 /= chat !! 2 && droppable chat == 1)
        , expect "an unseen result or a message was dropped"
            (take 2 dropped == take 2 chat && drop 3 dropped == drop 3 chat)
        , expect "dropping twice changed more" (dropOld dropped == dropped && droppable dropped == 0)
        , expect "the unseen result alone was not left out"
            (take 6 (dropNew chat) == take 6 chat && dropNew chat !! 6 /= chat !! 6)
        , expect "a message added after the results hid them, or was lost"
            (let more = object ["role" .= ("user" :: T.Text), "content" .= ("and this" :: T.Text)]
             in dropNew (chat ++ [more]) == dropNew chat ++ [more])
        , expect "a ticked choice doesn't get more goes" (timesAllowed True == 10 && timesAllowed False == 2)
        , expect "an impossible ticked choice is not asked about"
            (not (usable 0 False DropReads) && usable 2 False DropReads
              && not (usable 2 True Summarize) && usable 0 False Summarize && usable 0 True AnswerNow)
        , expect "a call cut off part way was taken for a whole one"
            (wholeArguments "{\"path\": \"a\"}" && not (wholeArguments "{\"path\": \"a") && not (wholeArguments ""))
        , expect "a cut reply with and without an answer read the same" (cutNote True /= cutNote False)
        , expect "a read was recorded wrongly"
            (readRecord "a.hs" 1 "x\ny\n[Lines 1 to 2 of 9. For more, read again with start_line 3.]" == "a.hs, lines 1 to 2 of 9"
              && readRecord "a.hs" 1 "x\n" == "a.hs, all of it" && readRecord "a.hs" 5 "x\n" == "a.hs, from line 5 to the end")
        , expect "the reads are not listed after a summary"
            ("a.hs, all of it" `T.isInfixOf` T.pack (show filed))
        , expect "nearly full too soon or too late" (not (nearlyFull 1000 750) && nearlyFull 1000 751)
        , expect "one read may fill more than a quarter" (readLimit 16384 0 == 12288)
        , expect "reads don't shrink as the context fills"
            (readLimit 16384 10000 < readLimit 16384 0 && readLimit 16384 16000 == 2000)
        , expect "the middle was not cut out"
            (B.length (encodeUtf8 cut) < 1100 && "start" `T.isPrefixOf` cut && "end" `T.isSuffixOf` cut)
        , expect "short text was cut" (fit 1000 "short" == "short")
        , expect "a summary that may hold folder files survived detaching"
            (forgetSummary filed /= filed && not ("the gist" `T.isInfixOf` T.pack (show (forgetSummary filed))))
        , expect "a summary without files was removed" (forgetSummary plain == plain)
        , expect "a message added after a summary lost its place"
            (cutAfterSummary after "and this" (Just 3) == 3)
        , expect "a summarized message kept a place that moved"
            (all ((== 2) . cutAfterSummary after "and this") [Just 2, Just 4, Just 9, Nothing]
              && cutAfterSummary [] "and this" (Just 3) == 2)
        , expect "an overflow was not recognised"
            (isOverflow "the request exceeds the available context size" && not (isOverflow "model not found"))
        ]
  mapM_ putStrLn failures
  unless (null failures) exitFailure
  putStrLn "Room checks passed."
