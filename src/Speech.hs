{-# LANGUAGE LambdaCase, OverloadedStrings, ScopedTypeVariables, TupleSections #-}

-- | Hearing and talking. Whisper and Piper (see packaging/speech.sh) do the
-- work on this computer, and ALSA's arecord and aplay the sound. Nothing goes
-- over a network, and each program runs only while it is wanted.
module Speech
  ( Speech (..), findSpeech
  , Recording, record, finishRecording, transcribe
  , readAloud, guessLanguage, pieces, heardWords
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import Data.Bits
import qualified Data.ByteString as B
import Data.ByteString.Builder
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isLetter, isSpace)
import Data.List (find)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Conc (getNumProcessors)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit
import System.FilePath
import System.IO
import System.Process

-- | What is installed here.
data Speech = Speech
  { listener :: Maybe (FilePath, FilePath)   -- ^ Whisper and its model
  , voices :: [(String, FilePath, FilePath)] -- ^ language, Piper and the voice
  , recorder, player :: Maybe FilePath
  }

findSpeech :: IO Speech
findSpeech = do
  home <- getXdgDirectory XdgData "local-speech"
  let own = home </> "bin" </> "whisper-cli"
      model = home </> "whisper.bin"
      piper = home </> "venv" </> "bin" </> "piper"
  built <- doesFileExist own
  whisper <- if built then pure (Just own) else findExecutable "whisper-cli"
  hasModel <- doesFileExist model
  found <- forM ["en", "pt"] $ \language -> do
    let voice = home </> "voices" </> language <.> "onnx"
    there <- mapM doesFileExist [piper, voice, voice <.> "json"]
    pure (if and there then Just (language, piper, voice) else Nothing)
  Speech (if hasModel then (,model) <$> whisper else Nothing) (catMaybes found)
    <$> findExecutable "arecord" <*> findExecutable "aplay"

---------------------------------------------------------------- listening

data Recording = Recording ProcessHandle (MVar B.ByteString)

-- | Start recording, up to two minutes. @ended@ is run when the recording
-- stops, whether because of that limit or because it was finished.
record :: Speech -> IO () -> IO (Maybe Recording)
record speech ended = case recorder speech of
  Nothing -> pure Nothing
  Just arecord -> handle (\(_ :: IOException) -> pure Nothing) $ do
    (_, output, _, process) <- createProcess
      (proc arecord ["-q", "-t", "raw", "-f", "S16_LE", "-r", "16000", "-c", "1", "-d", "120"])
        { std_out = CreatePipe }
    forM output $ \out -> do
      samples <- newEmptyMVar
      _ <- forkIO $ do
        B.hGetContents out >>= putMVar samples
        ended
      pure (Recording process samples)

-- | Stop, and give what was recorded as a WAV, if anything was.
finishRecording :: Recording -> IO (Maybe B.ByteString)
finishRecording (Recording process samples) = do
  terminateProcess process
  heard <- takeMVar samples
  _ <- waitForProcess process
  pure (if B.null heard then Nothing else Just (BL.toStrict (wav 16000 heard)))

-- | What was said, or "" for silence. Without a language ("en" or "pt")
-- Whisper works out which it was, which takes it about twice as long.
transcribe :: Speech -> Maybe Text -> B.ByteString -> IO Text
transcribe speech language audio = case listener speech of
  Nothing -> throwIO (userError "speech isn't installed")
  Just (whisper, model) -> withAudioFile audio $ \path -> do
    cores <- getNumProcessors
    let spoken' = fromMaybe "auto" (find (`elem` ["en", "pt"]) language)
    heard <- run whisper
      [ "-m", model, "-l", T.unpack spoken', "-t", show (max 1 (min 6 cores))
      -- flash attention garbles words with some models
      , "-nfa", "-nt", "-np", "-f", path ] ""
    pure (heardWords (TE.decodeUtf8With lenientDecode heard))

-- | Whisper's words on one line. It writes noises as "[Music]" or "(coughs)":
-- with nothing said besides, that is silence.
heardWords :: Text -> Text
heardWords text
  | T.any isAlphaNum (besides said) = said
  | otherwise = ""
  where
    said = T.strip (T.unwords (filter (not . T.null) (map T.strip (T.lines text))))
    -- what is left outside the brackets
    besides t = case T.break (`elem` ['[', '(']) t of
      (before, rest)
        | Just (open, inside) <- T.uncons rest
        , (_, end) <- T.break (== if open == '[' then ']' else ')') inside
        , not (T.null end) -> before <> besides (T.drop 1 end)
      _ -> t

-- | The recording as a file only you can read, in memory where the system
-- offers that, and gone afterwards.
withAudioFile :: B.ByteString -> (FilePath -> IO a) -> IO a
withAudioFile audio use = do
  place <- lookupEnv "XDG_RUNTIME_DIR" >>= maybe getTemporaryDirectory pure
  bracket (openBinaryTempFile place "hermit.wav")
    (\(path, h) -> hClose h >> removeFile path)
    (\(path, h) -> B.hPut h audio >> hClose h >> use path)

---------------------------------------------------------------- talking

-- | Say the text, a piece at a time so that it starts soon, and return when it
-- is done. Killing the thread stops it.
readAloud :: Speech -> Text -> IO ()
readAloud speech text = forM_ (player speech) $ \aplay -> do
  -- one piece is made ahead of the one playing
  ready <- newEmptyMVar
  -- judged from all of it, so that the voice doesn't change part way
  let language = guessLanguage text
      make = do
        forM_ (pieces 500 text) $ synthesize speech language >=> putMVar ready . Just . Right
        putMVar ready Nothing
      listen = takeMVar ready >>= \case
        Nothing -> pure ()
        Just (Left e) -> throwIO (e :: SomeException)
        Just (Right sound) -> play aplay sound >> listen
  bracket (forkFinally make (either (putMVar ready . Just . Left) pure)) killThread (const listen)

synthesize :: Speech -> String -> Text -> IO BL.ByteString
synthesize speech wanted text = do
  let ordered = [ v | v@(l, _, _) <- voices speech, l == wanted ] ++ voices speech
  case ordered of
    [] -> throwIO (userError "no voice is installed")
    (_, piper, voice) : _ -> do
      rate <- decodeFileStrict (voice <.> "json") >>= \found ->
        maybe (throwIO (userError "that voice has no sample rate")) pure
          (found >>= parseMaybe (withObject "voice" (\o -> o .: "audio" >>= (.: "sample_rate"))))
      wav rate <$> run piper ["-m", voice, "--output-raw"]
        (TE.encodeUtf8 (T.filter (\c -> c >= ' ' || isSpace c) text))

play :: FilePath -> BL.ByteString -> IO ()
play aplay sound = withCreateProcess (proc aplay ["-q", "-"]) { std_in = CreatePipe } $
  \input _ _ process -> do
    forM_ input $ \to ->
      handle (\(_ :: IOException) -> pure ()) (BL.hPut to sound >> hClose to)
    -- asked rather than waited for, so that the thread can be killed meanwhile
    let wait = getProcessExitCode process >>= \case
          Nothing -> threadDelay 100000 >> wait
          Just ExitSuccess -> pure ()
          Just (ExitFailure n) -> throwIO (userError (takeFileName aplay <> " failed with " <> show n))
    wait

-- | "en" or "pt", by the commonest words.
guessLanguage :: Text -> String
guessLanguage text
  | score portuguese + accented > score english = "pt"
  | otherwise = "en"
  where
    said = T.split (not . isLetter) (T.toLower text)
    score common = length (filter (`elem` common) said)
    accented = T.length (T.filter (`elem` ("ãõçáéíóúâêô" :: String)) (T.toLower text))
    english = T.words
      "the and of to is in that it you for with are this be on not or as have your can \
      \will but from an was if what how"
    portuguese = T.words
      "que não uma um de da para com você é os em na por mais como mas isso está são \
      \ou ao ele ela seu sua muito também já foi ser tem então obrigado sim \
      \tudo bem bom boa dia noite oi tchau"

-- | Text cut at the ends of sentences into pieces no longer than @longest@,
-- the first one short.
pieces :: Int -> Text -> [Text]
pieces longest text = gather True "" (concatMap fit (sentences text))
  where
    sentences = filter (not . T.null) . map T.strip . concatMap cut . T.lines
    cut line = case T.breakOn ". " line of
      (a, rest) | T.null rest -> [a]
                | otherwise -> (a <> ".") : cut (T.drop 2 rest)
    fit s
      | T.length s <= longest = [s]
      | otherwise =
          let (start, rest) = T.splitAt longest s
              whole = T.dropWhileEnd (not . isSpace) start
          in if T.null (T.strip whole) then start : fit rest
             else T.strip whole : fit (T.strip (T.drop (T.length whole) s))
    gather _ piece [] = [piece | not (T.null piece)]
    gather first piece (s : rest)
      | not (T.null piece), T.length piece + T.length s + 1 > longest = piece : gather False "" (s : rest)
      | first, T.length joined >= 80 = joined : gather False "" rest
      | otherwise = gather first joined rest
      where joined = if T.null piece then s else piece <> "\n" <> s

---------------------------------------------------------------- common

-- | Sixteen-bit mono samples with the header that says so.
wav :: Int -> B.ByteString -> BL.ByteString
wav rate samples = toLazyByteString $
  "RIFF" <> word32LE (36 + size) <> "WAVEfmt " <> word32LE 16 <> word16LE 1 <> word16LE 1
  <> word32LE (fromIntegral rate) <> word32LE (fromIntegral (rate `shiftL` 1)) <> word16LE 2
  <> word16LE 16 <> "data" <> word32LE size <> byteString samples
  where size = fromIntegral (B.length samples)

-- | Run a program, give it @input@ and collect what it writes.
run :: FilePath -> [String] -> B.ByteString -> IO B.ByteString
run program args input =
  withCreateProcess (proc program args)
    { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $
    \stdin' stdout' stderr' process -> case (stdin', stdout', stderr') of
      (Just to, Just from, Just noise) -> do
        -- read and dropped, so that the program never waits on a full pipe
        _ <- forkIO (handle (\(_ :: IOException) -> pure ()) (void (B.hGetContents noise)))
        handle (\(_ :: IOException) -> pure ()) (B.hPut to input >> hClose to)
        out <- B.hGetContents from
        waitForProcess process >>= \case
          ExitSuccess -> pure out
          ExitFailure n -> throwIO (userError (takeFileName program <> " failed with " <> show n))
      _ -> throwIO (userError (takeFileName program <> " couldn't be started"))
