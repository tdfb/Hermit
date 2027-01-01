{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

-- | Every network connection the app itself makes is in this file. (Commands
-- you let the model run are separate: see Sandbox.) There are three kinds:
--
--   1. The model server, always on 127.0.0.1.
--   2. The search program (SearXNG), also on 127.0.0.1. It passes what it is
--      asked on to public search engines, so the app asks you first.
--   3. 'fetchUrl', to the internet, only with your permission.
--
-- None of them uses proxy environment variables or follows redirects.
module Net
  ( newLocal, newWeb
  , listModels, contextLength, modelFolder, streamChat, Event (..), Reply (..), ToolCall (..)
  , Reasoning (..), reasoningLevels, reasoningFields
  , parseWebUrl, showUrl, urlHost, fetchUrl, stripHtml, searchAvailable, searchWeb
  ) where

import Control.Applicative ((<|>))
import Control.Exception (handle)
import Control.Monad (when)
import Data.Aeson
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, isAlpha, toLower)
import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.Read as TR
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import Network.URI
import System.Timeout (timeout)

newLocal, newWeb :: IO Manager
newLocal = newManager (managerSetProxy noProxy defaultManagerSettings)
  { managerResponseTimeout = responseTimeoutNone }  -- local models can be slow
newWeb = newManager (managerSetProxy noProxy tlsManagerSettings)

utf8 :: B.ByteString -> Text
utf8 = decodeUtf8With lenientDecode

---------------------------------------------------------------- model server

localRequest :: Int -> String -> IO Request
localRequest port endpoint = do
  r <- parseRequest ("http://127.0.0.1:" ++ show port ++ endpoint)
  pure r { redirectCount = 0 }

-- | Model names offered by the server on this port; empty if nothing answers.
-- Ollama's cloud models run on ollama.com, so they are left out.
listModels :: Manager -> Int -> IO [Text]
listModels mgr port = handle (\(_ :: HttpException) -> pure []) $ do
  req <- localRequest port "/v1/models"
  res <- timeout 3000000 (httpLbs req mgr)
  pure $ filter usable $ fromMaybe [] $ do
    body <- res
    v <- decode (responseBody body)
    parseMaybe (withObject "models" $ \o -> o .: "data" >>= mapM (withObject "model" (.: "id"))) v
  where
    usable m = not (any (`T.isSuffixOf` m) [":cloud", "-cloud"] || "embed" `T.isInfixOf` m)

-- | The context length the loaded model is running with, if the server says.
-- Each kind of server has its own address for it.
contextLength :: Manager -> Int -> Text -> IO (Maybe Int)
contextLength mgr port model =
  firstOf [ ask "/api/ps" ollama, ask "/api/v1/models" lmStudio, ask "/props" llamaServer ]
  where
    firstOf [] = pure Nothing
    firstOf (x : xs) = x >>= maybe (firstOf xs) (pure . Just)
    ask :: String -> (Value -> Parser Int) -> IO (Maybe Int)
    ask endpoint parser = handle (\(_ :: HttpException) -> pure Nothing) $ do
      req <- localRequest port endpoint
      res <- timeout 2000000 (httpLbs req mgr)
      pure $ do
        n <- res >>= decode . responseBody >>= parseMaybe parser
        if n > 0 then Just n else Nothing
    ollama = withObject "ps" $ \o -> o .: "models" >>= pick (\m -> do
      name <- m .: "name"
      other <- m .:? "model" .!= name
      if model `elem` [name, other] then m .: "context_length" else fail "another model")
    lmStudio = withObject "models" $ \o -> o .: "models" >>= pick (\m -> do
      key <- m .:? "key" .!= ""
      m .: "loaded_instances" >>= pick (\i -> do
        ident <- i .: "id"
        if model `elem` [key, ident] then i .: "config" >>= (.: "context_length")
        else fail "another model"))
    llamaServer = withObject "props" $ \o -> o .: "default_generation_settings" >>= (.: "n_ctx")
    -- the first entry the function accepts
    pick :: (Object -> Parser a) -> [Object] -> Parser a
    pick f = foldr (\x rest -> f x <|> rest) (fail "not found")

-- | The folder the server loads this model from, if it says. Ollama names the
-- file in the model's description; llama-server reports the one it has loaded.
-- LM Studio doesn't say.
modelFolder :: Manager -> Int -> Text -> IO (Maybe Text)
modelFolder mgr port model = do
  described <- askServer mgr port "/api/show" (Just (object ["model" .= model])) ollama
  case described of
    Just folder -> pure (Just folder)
    Nothing -> askServer mgr port "/props" Nothing llamaServer
  where
    ollama = withObject "show" $ \o -> do
      about <- o .: "modelfile"
      let stored = [ folder
                   | Just file' <- map (T.stripPrefix "FROM ") (T.lines about)
                   , Just folder <- [before "blobs" (T.strip file')] ]
      case stored of
        folder : _ -> pure folder
        [] -> fail "no file named"
    llamaServer = withObject "props" $ \o -> do
      file' <- o .: "model_path"
      maybe (fail "no folder") pure (parent file')
    -- everything above the folder of this name, or above the file
    before name file' =
      let (start, end) = T.breakOnEnd name (T.map slash file')
          folder = T.dropEnd (T.length name + 1) start
      in if T.isPrefixOf "/" end && not (T.null folder) then Just (T.take (T.length folder) file') else Nothing
    parent file' = case T.breakOnEnd "/" (T.map slash file') of
      (start, _) | T.length start > 1 -> Just (T.take (T.length start - 1) file')
      _ -> Nothing
    slash c = if c == '\\' then '/' else c

-- | One question to the model server: a GET, or a POST if there is a body.
askServer :: Manager -> Int -> String -> Maybe Value -> (Value -> Parser a) -> IO (Maybe a)
askServer mgr port endpoint send parser = handle (\(_ :: HttpException) -> pure Nothing) $ do
  req <- localRequest port endpoint
  let request = maybe req (\v -> req { method = "POST", requestBody = RequestBodyLBS (encode v) }) send
  res <- timeout 3000000 (httpLbs request mgr)
  pure (res >>= decode . responseBody >>= parseMaybe parser)

---------------------------------------------------------------- reasoning levels

-- | How a server is told how hard the model should think.
data Reasoning
  = ViaTemplate  -- ^ llama-server hands settings to the model's chat template
  | ViaEffort    -- ^ Ollama takes OpenAI's reasoning_effort

-- | The levels this model offers, hardest first, and the one it starts at.
-- Nothing if it has none, or the server doesn't say.
reasoningLevels :: Manager -> Int -> Text -> IO (Maybe (Reasoning, [Text], Text))
reasoningLevels mgr port model = do
  listed <- askServer mgr port "/api/show" (Just (object ["model" .= model])) ollama
  case listed of
    Just found -> pure (Just found)
    Nothing -> askServer mgr port "/props" Nothing llamaServer
  where
    ollama = withObject "show" $ \o -> do
      thinking <- o .: "thinking"
      values <- thinking .: "values"
      standard <- thinking .:? "default"
      let names = sortOn rank [ n | Just n <- map level values ]
          usual = case standard >>= level of
            Just n | n `elem` names -> n
            _ | "high" `elem` names -> "high"
            _ -> T.concat (take 1 names)
      -- a plain on/off switch is not a choice of levels
      if all (== "off") names then fail "no levels" else pure (ViaEffort, names, usual)
    llamaServer = withObject "props" $ \o -> do
      template <- o .: "chat_template"
      -- the template lists the levels it accepts; these are Qwen4's
      if all (`T.isInfixOf` template) ["reasoning_effort", "'xhigh'", "'high'", "'low'", "'off'"]
        then pure (ViaTemplate, ["xhigh", "high", "low", "off"], "high")
        else fail "no levels"
    level (String "none") = Just "off"
    level (String name) = Just name
    level (Bool False) = Just "off"
    level _ = Nothing
    order = ["max", "xhigh", "high", "medium", "low", "minimal", "off"]
    rank name = fromMaybe (length order) (elemIndex name order)

-- | What a chat request says to get this level.
reasoningFields :: Reasoning -> Text -> [Pair]
reasoningFields ViaTemplate level =
  -- llama-server assumes thinking is on, which the template refuses with "off"
  [ "chat_template_kwargs" .= object
      [ "reasoning_effort" .= level, "enable_thinking" .= (level /= "off") ] ]
reasoningFields ViaEffort level =
  [ "reasoning_effort" .= (if level == "off" then "none" else level) ]

data ToolCall = ToolCall { callId, callName, callArgs :: Text }
data Reply = Reply
  { replyText :: Text
  , replyCalls :: [ToolCall]
  , replyPrompt :: Maybe Int  -- ^ tokens the server says it was sent, if it says
  , replyCut :: Bool           -- ^ it ran out of room: context, or a length limit
  }
data Event = Thinking Text | Chunk Text

-- One streamed piece of a reply.
data Delta = Delta { dText, dThought :: Text, dCalls :: [(Int, ToolCall)], dPrompt :: Maybe Int, dCut :: Bool }

parseDelta :: Value -> Parser Delta
parseDelta = withObject "chunk" $ \o -> do
  choices <- o .:? "choices" .!= []
  prompt <- o .:? "usage" >>= maybe (pure Nothing) (withObject "usage" (.:? "prompt_tokens"))
  case choices of
    [] -> pure (Delta "" "" [] prompt False)
    (c : _) -> do
      d <- c .:? "delta" .!= mempty
      text <- d .:? "content" .!= ""
      r1 <- d .:? "reasoning" .!= ""
      r2 <- d .:? "reasoning_content" .!= ""
      calls <- d .:? "tool_calls" .!= [] >>= mapM call
      finish <- c .:? "finish_reason"
      pure (Delta text (r1 <> r2) calls prompt (finish == Just ("length" :: Text)))
  where
    call = withObject "tool_call" $ \t -> do
      i <- t .:? "index" .!= 0
      cid <- t .:? "id" .!= ""
      f <- t .:? "function" .!= mempty
      name <- f .:? "name" .!= ""
      args <- f .:? "arguments" .!= String ""
      let argText = case args of
            String s -> s
            other -> utf8 (BL.toStrict (encode other))
      pure (i, ToolCall cid name argText)

-- Tool calls arrive in fragments. The list is newest first.
merge :: [(Int, ToolCall)] -> (Int, ToolCall) -> [(Int, ToolCall)]
merge acc (i, new) = case break ((== i) . fst) acc of
  (before, (_, old) : after)
    | T.null (callId new) || T.null (callId old) || callId new == callId old ->
        before ++ (i, ToolCall (callId old `orElse` callId new)
                               (callName old `orElse` callName new)
                               (callArgs old <> callArgs new)) : after
  _ -> (i, new) : acc
  where orElse a b = if T.null a then b else a

-- | POST /v1/chat/completions with streaming. 'Left' is an error from the server.
streamChat :: Manager -> Int -> Value -> (Event -> IO ()) -> IO (Either Text Reply)
streamChat mgr port body emit = do
  base <- localRequest port "/v1/chat/completions"
  let req = base { method = "POST"
                 , requestHeaders = [("Content-Type", "application/json")]
                 , requestBody = RequestBodyLBS (encode body) }
  withResponse req mgr $ \res ->
    if statusCode (responseStatus res) /= 200
      then do
        said <- utf8 . BL.toStrict <$> brReadSome (responseBody res) 2000
        -- some errors come with no text at all, so give at least the number
        pure (Left (if T.null (T.strip said) then "HTTP " <> T.pack (show (statusCode (responseStatus res))) else said))
      else go (responseBody res) "" [] [] Nothing False
  where
    -- texts and calls are accumulated newest first
    go reader buf texts calls prompt cut = do
      chunk <- brRead reader
      let parts = BC.split '\n' (buf <> chunk)
          (complete, rest)
            | B.null chunk || null parts = (parts, "")
            | otherwise = (init parts, last parts)
          step [] ts cs p x
            | B.null chunk = done ts cs p x
            | otherwise = go reader rest ts cs p x
          step (l : more) ts cs p x = case BC.strip <$> BC.stripPrefix "data:" l of
            Nothing -> step more ts cs p x
            Just "[DONE]" -> done ts cs p x
            Just raw -> case decodeStrict raw of
              Nothing -> step more ts cs p x
              Just v
                | Just err <- parseMaybe (withObject "error" (.: "error")) v ->
                    pure (Left (utf8 (BL.toStrict (encode (err :: Value)))))
                | otherwise -> case parseMaybe parseDelta v of
                    Nothing -> step more ts cs p x
                    Just d -> do
                      when (not (T.null (dThought d))) (emit (Thinking (dThought d)))
                      when (not (T.null (dText d))) (emit (Chunk (dText d)))
                      step more (dText d : ts) (foldl merge cs (dCalls d)) (dPrompt d <|> p) (x || dCut d)
      step complete texts calls prompt cut

    done ts cs p x = pure (Right (Reply (T.concat (reverse ts)) (number (reverse (map snd cs))) p x))
    number cs = [ if T.null (callId c) then c { callId = "call_" <> T.pack (show n) } else c
                | (n, c) <- zip [0 :: Int ..] cs ]

---------------------------------------------------------------- the web

-- | Only plain http(s) addresses, with no embedded user name or password.
parseWebUrl :: Text -> Either Text URI
parseWebUrl t
  | T.length t > 2000 = Left "The address is longer than 2000 characters."
  | otherwise = case parseURI (T.unpack (T.strip t)) of
      Just u
        | map toLower (uriScheme u) `elem` ["http:", "https:"]
        , Just a <- uriAuthority u
        , not (null (uriRegName a))
        , null (uriUserInfo a) -> Right u { uriFragment = "" }
      _ -> Left "Not a valid http or https address."

showUrl :: URI -> Text
showUrl u = T.pack (uriToString id u "")

urlHost :: URI -> Text
urlHost = T.pack . maybe "" uriRegName . uriAuthority

-- | A single GET with no cookies. The result is text for the model to read.
fetchUrl :: Manager -> URI -> IO Text
fetchUrl mgr uri = handle (\(e :: HttpException) -> pure ("Request failed: " <> brief e)) $ do
  base <- requestFromURI uri
  let req = base { redirectCount = 0, cookieJar = Nothing
                 , requestHeaders = [("User-Agent", "hermit")] }
  result <- timeout 30000000 $ withResponse req mgr $ \res -> do
    let code = statusCode (responseStatus res)
        header n = utf8 <$> lookup n (responseHeaders res)
        kind = T.toLower (fromMaybe "text/plain" (header "Content-Type"))
    case header "Location" of
      Just loc | code >= 300 && code < 400 ->
        pure ("HTTP " <> tshow code <> ": the page moved to " <> absolute loc
              <> ". Call fetch_url_content with that address to follow it.")
      _ | not (any (`T.isInfixOf` kind) ["text/", "json", "xml"]) ->
            pure ("HTTP " <> tshow code <> ": not a text page (" <> kind <> ").")
        | otherwise -> do
            let most = 500000
            bytes <- brReadSome (responseBody res) most
            let raw = utf8 (BL.toStrict bytes)
                text = if "html" `T.isInfixOf` kind then stripHtml raw else raw
                -- either we stopped reading, or the text is too long to pass on
                cut = if BL.length bytes >= fromIntegral most || T.length text > 8000 then "\n[cut off here]" else ""
            pure ("HTTP " <> tshow code <> "\n" <> T.take 8000 text <> cut)
  pure (fromMaybe "Request timed out after 30 seconds." result)
  where
    tshow :: Show a => a -> Text
    tshow = T.pack . show
    brief (HttpExceptionRequest _ c) = T.take 300 (tshow c)
    brief e = T.take 300 (tshow e)
    absolute loc = case parseURIReference (T.unpack loc) of
      Just r -> showUrl (r `relativeTo` uri)
      Nothing -> loc

---------------------------------------------------------------- searching

-- | Whether a SearXNG search program is answering on this computer.
searchAvailable :: Manager -> Int -> IO Bool
searchAvailable mgr port = handle (\(_ :: HttpException) -> pure False) $ do
  req <- localRequest port "/healthz"
  res <- timeout 1000000 (httpLbs req mgr)
  pure (maybe False ((== 200) . statusCode . responseStatus) res)

-- | Ask SearXNG, which passes the query on to public search engines.
searchWeb :: Manager -> Int -> Text -> IO Text
searchWeb mgr port wanted = handle (\(e :: HttpException) -> pure ("The search failed: " <> T.take 200 (T.pack (show e)))) $ do
  req <- localRequest port "/search"
  let asked = setQueryString [("q", Just (encodeUtf8 wanted)), ("format", Just "json")] req
  result <- timeout 30000000 $ withResponse asked mgr $ \res ->
    if statusCode (responseStatus res) /= 200
      then pure ("The search program answered HTTP " <> T.pack (show (statusCode (responseStatus res))) <> ".")
      else do
        bytes <- brReadSome (responseBody res) (2 * 1024 * 1024)
        pure (maybe "The search program's answer couldn't be read." format
                (decode bytes >>= parseMaybe hits))
  pure (fromMaybe "The search timed out." result)
  where
    hits = withObject "search" $ \o -> o .: "results" >>= mapM (withObject "result" $ \r ->
      (,,) <$> r .:? "title" .!= "" <*> r .:? "url" .!= "" <*> r .:? "content" .!= "")
    format :: [(Text, Text, Text)] -> Text
    format [] = "No results."
    format found = T.intercalate "\n\n"
      [ T.take 200 title <> "\n" <> T.take 500 url <> "\n" <> T.take 500 content
      | (title, url, content) <- take 8 found ]

-- Rough HTML to text: enough for a model to read, not a real parser.
stripHtml :: Text -> Text
stripHtml = squash . go
  where
    go t = case T.breakOn "<" t of
      (before, rest)
        | T.null rest -> before
        | otherwise ->
            let after = T.drop 1 rest
                name = T.toLower (T.takeWhile isAlpha after)
                isTag = maybe False (\(c, _) -> isAlpha c || c `elem` ("/!?" :: String)) (T.uncons after)
                skipTag = T.drop 1 . T.dropWhile (/= '>')
            in before <> if not isTag then "<" <> go after
                         else if name `elem` ["script", "style"]
                           then go (skipTag (closing ("</" <> name) after))
                           else " " <> go (skipTag after)
    closing end t =
      let (_, rest) = T.breakOn "</" t
      in if T.null rest || T.toLower (T.take (T.length end) rest) == end
           then rest else closing end (T.drop 2 rest)
    squash = T.unlines . filter (not . T.null) . map (T.unwords . T.words) . T.lines
           . entities
    -- One pass, so what one entity turns into is never read as part of another.
    entities t = case T.splitOn "&" t of
      first : rest -> T.concat (first : map entity rest)
      [] -> t
    entity piece = case T.breakOn ";" piece of
      (name, after)
        | not (T.null after), T.length name <= 8, Just c <- character name -> T.cons c (T.drop 1 after)
      _ -> "&" <> piece
    character name = case name of
      "amp" -> Just '&'
      "lt" -> Just '<'
      "gt" -> Just '>'
      "quot" -> Just '"'
      "apos" -> Just '\''
      "nbsp" -> Just ' '
      _ | Just hex <- T.stripPrefix "#x" name <|> T.stripPrefix "#X" name -> numbered TR.hexadecimal hex
        | Just digits <- T.stripPrefix "#" name -> numbered TR.decimal digits
        | otherwise -> Nothing
    numbered :: TR.Reader Int -> Text -> Maybe Char
    numbered reader digits = case reader digits of
      Right (n, left) | T.null left, n > 0, n <= 0x10FFFF -> Just (chr n)
      _ -> Nothing
