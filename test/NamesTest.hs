{-# LANGUAGE OverloadedStrings #-}

-- | How model names read.
module Main (main) where

import Control.Monad
import Data.IORef
import Data.Text (Text)
import System.Exit

import Names

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let among :: [Text] -> Text -> Text -> IO ()
      among others model wanted = do
        let got = modelTitle others model
        unless (got == wanted) $ do
          putStrLn ("FAILED: " <> show model <> " reads as " <> show got <> ", not " <> show wanted)
          modifyIORef failures (+ 1)
      reads' model = among [model] model
  reads' "/home/u/models/Qwen4-35B-A3B-UD-Q4_K_M-00001-of-00003.gguf" "Qwen4 35B"
  reads' "Qwen3.8-8B-Instruct-Q8_0.gguf" "Qwen3.8 8B"
  reads' "C:\\models\\Qwen3.8-Coder-30B-IQ3_S.GGUF" "Qwen3.8 Coder 30B"
  reads' "/m/mistral-7b-instruct-v0.2.Q4_K_M.gguf" "mistral 7B v0.2"
  reads' "/m/gemma-4-E4B-it-BF16.gguf" "gemma 4 E4B"
  reads' "/m/Mixtral-8x7b.i1-IQ4_XS.gguf" "Mixtral 8x7B"
  reads' "/m/Qwen3-8B-abliterated-v2.Q4_K_M.gguf" "Qwen3 8B v2 (Abliterated)"
  reads' "/m/Qwen4-35B-A3B-Uncensored-Q4_K_M.gguf" "Qwen4 35B (Uncensored)"
  reads' "/m/gemma-3-12b-it-heretic.gguf" "gemma 3 12B (Abliterated)"
  reads' "/hub/models--x--Qwen4-abliterated-GGUF/snapshots/1f/model-Q4_K_M.gguf" "model (Abliterated)"
  reads' "/m/Q4_K_M.gguf" "Q4_K_M"
  reads' "qwen3:8b" "qwen3:8b"
  reads' "huihui_ai/qwen3-abliterated:8b" "huihui_ai/qwen3-abliterated:8b"
  let twins = ["/m/Qwen4-35B-Q4_K_M.gguf", "/m/Qwen4-35B-Q8_0.gguf", "/m/Qwen4-35B-abliterated-Q4_K_M.gguf"]
  zipWithM_ (among twins) twins ["Qwen4 35B (Q4_K_M)", "Qwen4 35B (Q8_0)", "Qwen4 35B (Abliterated)"]
  let copies = ["/a/Qwen4-35B-Q4_K_M.gguf", "/b/Qwen4-35B-Q4_K_M.gguf"]
  zipWithM_ (among copies) copies copies
  total <- readIORef failures
  when (total > 0) exitFailure
  putStrLn "Name checks passed."
