{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newMVar, putMVar, takeMVar)
import Control.Exception (bracket, catch, SomeException)
import Control.Monad (unless, void)
import Data.Aeson (Value (..), decodeStrict', encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , Socket
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , getSocketName
  , listen
  , setSocketOption
  , socket
  , tupleToHostAddress
  )
import qualified Network.Socket.ByteString as NSB
import Nodecode
import Nodecode.SSE (SseEvent (..), emptySseParser, feedSseBytes, finishSse)
import System.Exit (exitFailure)

type Handler = ByteString -> ByteString -> [(ByteString, ByteString)] -> ByteString -> [ByteString]

data TestState = TestState
  { tsPassed :: Int
  , tsFailed :: Int
  }

runCheck :: IORef TestState -> String -> IO (Either String ()) -> IO ()
runCheck ref name action = do
  res <- action `catch` \(e :: SomeException) -> pure (Left ("unexpected exception: " ++ show e))
  case res of
    Right () -> do
      modifyIORef' ref (\s -> s { tsPassed = tsPassed s + 1 })
      putStrLn ("PASS: " ++ name)
    Left msg -> do
      modifyIORef' ref (\s -> s { tsFailed = tsFailed s + 1 })
      putStrLn ("FAIL: " ++ name ++ " - " ++ msg)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq label expected actual
  | expected == actual = Right ()
  | otherwise = Left (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

expectTrue :: String -> Bool -> Either String ()
expectTrue _ True  = Right ()
expectTrue msg False = Left msg

httpResponse :: ByteString -> ByteString -> [(ByteString, ByteString)] -> ByteString -> [ByteString]
httpResponse statusLine contentType extraHeaders body =
  [ BS.concat $
      [ "HTTP/1.1 " <> statusLine <> "\r\n"
      , "Content-Type: " <> contentType <> "\r\n"
      , "Content-Length: " <> BS8.pack (show (BS.length body)) <> "\r\n"
      , "Connection: close\r\n"
      ]
        ++ [ k <> ": " <> v <> "\r\n" | (k, v) <- extraHeaders ]
        ++ ["\r\n", body]
  ]

withMockServer :: Handler -> (Text -> IO a) -> IO a
withMockServer handler action =
  bracket openSock close $ \lsock -> do
    addr <- getSocketName lsock
    let port = case addr of
          SockAddrInet p _ -> fromIntegral p :: Int
          _                -> error "expected IPv4 socket"
    tid <- forkIO (acceptLoop lsock)
    res <- action ("http://127.0.0.1:" <> T.pack (show port) <> "/v1")
    killThread tid
    pure res
  where
    openSock = do
      s <- socket AF_INET Stream 0
      setSocketOption s ReuseAddr 1
      bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen s 16
      pure s

    acceptLoop lsock = do
      (conn, _) <- accept lsock
      void $ forkIO (handleConn conn `catch` \(_ :: SomeException) -> close conn)
      acceptLoop lsock

    handleConn conn = do
      (methodBs, pathBs, hdrs, bodyBs) <- readHttpRequest conn
      let chunks = handler methodBs pathBs hdrs bodyBs
      mapM_ (NSB.sendAll conn) chunks
      close conn

readHttpRequest :: Socket -> IO (ByteString, ByteString, [(ByteString, ByteString)], ByteString)
readHttpRequest conn = do
  raw <- readUntilHeaders BS.empty
  let (hdrBlock, rest) = splitHeaderBody raw
      hdrLines = BS8.split '\n' hdrBlock
      reqLine = stripCR (case hdrLines of (x : _) -> x; [] -> "")
      parts = BS8.words reqLine
      (m, p) = case parts of
        (m' : p' : _) -> (m', p')
        _             -> ("", "")
      hdrs =
        [ (BS8.map toLowerAscii (BS8.strip k), BS8.strip (BS.drop 1 v))
        | line <- drop 1 hdrLines
        , let clean = stripCR line
        , not (BS.null clean)
        , let (k, v) = BS8.break (== ':') clean
        , not (BS.null v)
        ]
      contentLen =
        case lookup "content-length" hdrs of
          Just v  -> maybe 0 id (readMaybeInt (BS8.unpack v))
          Nothing -> 0
  body <- readExact conn contentLen rest
  pure (m, p, hdrs, body)
  where
    readUntilHeaders acc =
      if "\r\n\r\n" `BS.isInfixOf` acc
        then pure acc
        else do
          chunk <- NSB.recv conn 4096
          if BS.null chunk then pure acc else readUntilHeaders (acc <> chunk)

    splitHeaderBody bs =
      let (h, t) = BS.breakSubstring "\r\n\r\n" bs
       in (h, BS.drop 4 t)

    readExact c target acc
      | BS.length acc >= target = pure (BS.take target acc)
      | otherwise = do
          chunk <- NSB.recv c 4096
          if BS.null chunk
            then pure acc
            else readExact c target (acc <> chunk)

    stripCR bs =
      case BS8.unsnoc bs of
        Just (pfx, '\r') -> pfx
        _                -> bs

    toLowerAscii ch
      | ch >= 'A' && ch <= 'Z' = toEnum (fromEnum ch + 32)
      | otherwise              = ch

    readMaybeInt s = case reads s of
      [(n, "")] -> Just n
      _         -> Nothing

mkClient :: Text -> Maybe Text -> IO Client
mkClient baseUrl mKey = do
  mgr <- newManager defaultManagerSettings
  let cfg0 = withBaseUrl baseUrl defaultConfig
      cfg = maybe cfg0 (`withApiKey` cfg0) mKey
  pure (newClientWithManager mgr cfg)

main :: IO ()
main = do
  ref <- newIORef (TestState 0 0)

  -- 1. Pure SSE parser tests
  runCheck ref "SSE chunk boundary parsing and [DONE]" $ do
    let p0 = emptySseParser
        (e1, p1) = feedSseBytes p0 ": keep-alive\r\n\r\ndata: {\"a\":"
        (e2, p2) = feedSseBytes p1 "1}\r\n\r\ndata: line1\ndata: line2\n\ndata: [DONE]\n\n"
        e3 = finishSse p2
    pure $ do
      expectEq "e1" [] e1
      expectEq "e2" [SseData "{\"a\":1}", SseData "line1\nline2", SseDone] e2
      expectEq "e3" [] e3

  -- 2. Reasoning fallback helper test
  runCheck ref "Message and Delta reasoning fallback" $ do
    let m1 = (assistantMessage "ok") { msgReasoning = Just "r1", msgReasoningContent = Just "r2" }
        m2 = (assistantMessage "ok") { msgReasoning = Just "", msgReasoningContent = Just "r2" }
        d1 = ChunkDelta Nothing Nothing Nothing (Just "dr2") Nothing
    pure $ do
      expectEq "prefer reasoning" (Just "r1") (messageReasoningText m1)
      expectEq "fallback reasoning_content" (Just "r2") (messageReasoningText m2)
      expectEq "delta fallback" (Just "dr2") (deltaReasoningText d1)

  -- 3. ListModels + GetModel wire test (unauthenticated)
  runCheck ref "listModels and getModel decode live schema without API key" $ do
    let modelsJson =
          "{\"object\":\"list\",\"data\":["
            <> "{\"id\":\"nodecode-cyber-v1\",\"object\":\"model\",\"created\":0,\"owned_by\":\"nodecode\","
            <> "\"name\":\"Cyber v1\",\"kind\":\"chat\",\"context_length\":1048576,\"max_output_tokens\":131072,"
            <> "\"pricing\":{\"input_per_million\":0.33,\"cached_input_per_million\":0.009,\"output_per_million\":1.32,"
            <> "\"currency\":\"usd\",\"long_context\":{\"over_tokens\":262144,\"cached_input_times\":4}}},"
            <> "{\"id\":\"nodecode-image-v1\",\"object\":\"model\",\"created\":0,\"owned_by\":\"nodecode\","
            <> "\"kind\":\"image\",\"context_length\":null,\"max_output_tokens\":null,"
            <> "\"pricing\":{\"per_image\":0.04,\"currency\":\"usd\"}}"
            <> "],\"onboarding\":{\"openapi_url\":\"https://nodecode.ai/openapi.json\"}}"
        oneModelJson =
          "{\"id\":\"nodecode-cyber-v1\",\"object\":\"model\",\"created\":0,\"owned_by\":\"nodecode\",\"context_length\":1048576}"
        handler m p hdrs _ =
          case (m, p) of
            ("GET", "/v1/models")
              | lookup "authorization" hdrs == Nothing ->
                  httpResponse "200 OK" "application/json" [] modelsJson
            ("GET", "/v1/models/nodecode-cyber-v1") ->
              httpResponse "200 OK" "application/json" [] oneModelJson
            _ -> httpResponse "404 Not Found" "application/json" [] "{\"error\":\"not_found\"}"
    withMockServer handler $ \baseUrl -> do
      client <- mkClient baseUrl Nothing
      rList <- listModels client
      rOne <- getModel client "nodecode-cyber-v1"
      rEmpty <- getModel client "   "
      pure $ do
        ml <- either (Left . show) Right rList
        expectEq "model count" 2 (length (modelListData ml))
        cyber <- case modelListData ml of (x : _) -> Right x; [] -> Left "empty model list"
        expectEq "cyber context" (Just 1048576) (modelContextLength cyber)
        expectEq "cached pricing" (Just 0.009) (modelPricing cyber >>= pricingCachedInputPerMillion)
        expectEq "long context" (Just (LongContextPricing 262144 4)) (modelPricing cyber >>= pricingLongContext)
        expectEq "onboarding openapi" (Just "https://nodecode.ai/openapi.json") (modelListOnboarding ml >>= onboardingOpenApiUrl)
        m1 <- either (Left . show) Right rOne
        expectEq "single model id" "nodecode-cyber-v1" (modelId m1)
        case rEmpty of
          Left (InvalidArgument _) -> Right ()
          other                    -> Left ("expected InvalidArgument, got " ++ show other)

  -- 4. ChatCompletion wire test
  runCheck ref "createChatCompletion auth, defaults, reasoning, and token usage" $ do
    capturedBody <- newMVar BS.empty
    let respJson =
          "{\"id\":\"chatcmpl-1\",\"object\":\"chat.completion\",\"created\":1700000000,"
            <> "\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"message\":"
            <> "{\"role\":\"assistant\",\"reasoning\":\"check ports\",\"content\":\"Start with banner grab.\"},"
            <> "\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":120,\"completion_tokens\":45,"
            <> "\"total_tokens\":165,\"prompt_tokens_details\":{\"cached_tokens\":100},"
            <> "\"completion_tokens_details\":{\"reasoning_tokens\":30}}}"
        handler m p hdrs body =
          if m == "POST"
            && p == "/v1/chat/completions"
            && lookup "authorization" hdrs == Just "Bearer sk-nc-test"
            then httpResponse "200 OK" "application/json" [] respJson
            else httpResponse "401 Unauthorized" "application/json" [] ("{\"error\":\"bad_auth\",\"body\":" <> body <> "}")
    withMockServer (\m p h b -> if m == "POST" then handler m p h b else httpResponse "405 Method Not Allowed" "text/plain" [] "") $ \baseUrl -> do
      client <- mkClient baseUrl (Just "sk-nc-test")
      let req = (defaultChatRequest [userMessage "hello"]) { chatModel = "", chatMaxTokens = Just 512 }
      res <- createChatCompletion client req
      void (takeMVar capturedBody)
      putMVar capturedBody (LBS.toStrict (encode req))
      pure $ do
        resp <- either (Left . show) Right res
        expectEq "content" (Just "Start with banner grab.") (firstChoiceContent resp)
        expectEq "reasoning" (Just "check ports") (firstChoiceReasoning resp)
        expectEq "cached_tokens" (Just 100) (chatRespUsage resp >>= usagePromptTokensDetails >>= Just . promptCachedTokens)
        expectEq "reasoning_tokens" (Just 30) (chatRespUsage resp >>= usageCompletionTokensDetails >>= Just . completionReasoningTokens)

  -- 5. Streaming SSE wire test
  runCheck ref "streamChatCompletion incremental SSE chunks with reasoning and usage" $ do
    let sseChunks =
          [ "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n"
          , "data: {\"id\":\"c1\",\"object\":\"chat.completion.chunk\",\"created\":1,\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"role\":\"assistant\",\"reasoning\":\"step 1\"}}]}\n\n"
          , "data: {\"id\":\"c1\",\"object\":\"chat.completion.chunk\",\"created\":1,\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Hello \"}}]}\n\n"
          , "data: {\"id\":\"c1\",\"object\":\"chat.completion.chunk\",\"created\":1,\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"world\"},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15}}\n\n"
          , "data: [DONE]\n\n"
          ]
        handler m p hdrs body =
          case decodeStrict' body of
            Just (Object _)
              | m == "POST"
                  && p == "/v1/chat/completions"
                  && lookup "accept" hdrs == Just "text/event-stream" ->
                  sseChunks
            _ -> httpResponse "400 Bad Request" "application/json" [] "{\"error\":\"bad_stream_req\"}"
    withMockServer handler $ \baseUrl -> do
      client <- mkClient baseUrl (Just "sk-nc-test")
      chunksRef <- newIORef ([] :: [ChatCompletionChunk])
      res <- streamChatCompletion client (defaultChatRequest [userMessage "hi"]) (\c -> modifyIORef' chunksRef (c :))
      chunks <- reverse <$> readIORef chunksRef
      pure $ do
        either (Left . show) Right res
        expectEq "chunk count" 3 (length chunks)
        let reasonings = [ r | ch <- chunks, c <- chunkChoices ch, Just r <- [deltaReasoningText (chunkChoiceDelta c)] ]
            contents = [ t | ch <- chunks, c <- chunkChoices ch, Just t <- [deltaContent (chunkChoiceDelta c)] ]
        expectEq "stream reasoning" ["step 1"] reasonings
        expectEq "stream content" ["Hello ", "world"] contents
        finalChunk <- case reverse chunks of (x : _) -> Right x; [] -> Left "empty chunks"
        expectTrue "final chunk has usage" (isJust (chunkUsage finalChunk))

  -- 6. Usage + Image generation wire test
  runCheck ref "getUsage micros conversion and generateImage base64 decode" $ do
    let samplePng = "\137PNG\r\n\26\nTESTDATA"
        b64Png = B64.encode samplePng
        usageJson =
          "{\"object\":\"usage\",\"plan\":null,\"balance\":[{\"currency\":\"usd\",\"micros\":12500000}],\"pays\":\"balance\"}"
        imgJson =
          "{\"created\":1700000000,\"data\":[{\"b64_json\":\"" <> b64Png <> "\",\"revised_prompt\":\"clean diagram\"}]}"
        handler m p _ _ =
          case (m, p) of
            ("GET", "/v1/usage") -> httpResponse "200 OK" "application/json" [] usageJson
            ("POST", "/v1/images/generations") -> httpResponse "200 OK" "application/json" [] imgJson
            _ -> httpResponse "404 Not Found" "application/json" [] "{}"
    withMockServer handler $ \baseUrl -> do
      client <- mkClient baseUrl (Just "sk-nc-test")
      rUsage <- getUsage client
      rImg <- generateImage client (defaultImageRequest "white background chart")
      pure $ do
        u <- either (Left . show) Right rUsage
        expectEq "balance count" 1 (length (accountUsageBalance u))
        bal <- case accountUsageBalance u of (x : _) -> Right x; [] -> Left "empty balance"
        expectEq "balance amount" 12.5 (balanceAmount bal)
        imgResp <- either (Left . show) Right rImg
        expectEq "image count" 1 (length (imageRespData imgResp))
        img0 <- case imageRespData imgResp of (x : _) -> Right x; [] -> Left "empty images"
        decoded <- either (Left . T.unpack) Right (decodeImageBytes img0)
        expectEq "decoded image bytes" samplePng decoded

  -- 7. Typed HTTP 402/429/401 error decoding
  runCheck ref "typed 402 refill, 429 rate-limit, and 401 auth errors" $ do
    let err402 =
          "{\"error\":{\"message\":\"Insufficient balance\",\"type\":\"billing_error\",\"code\":\"insufficient_balance\","
            <> "\"refill\":{\"url\":\"https://nodecode.ai/api/v1/agent/orders\",\"method\":\"POST\",\"auth\":\"bearer\",\"min_usd\":5}}}"
        err429 = "{\"error\":\"rate_limit_exceeded\",\"message\":\"Too many concurrent requests\"}"
        err401 = "{\"error\":{\"message\":\"Invalid API key\",\"code\":\"unauthorized\"}}"
        handler _ p _ _ =
          case p of
            "/v1/usage"  -> httpResponse "402 Payment Required" "application/json" [("X-Request-Id", "req-402")] err402
            "/v1/models" -> httpResponse "429 Too Many Requests" "application/json" [] err429
            _            -> httpResponse "401 Unauthorized" "application/json" [] err401
    withMockServer handler $ \baseUrl -> do
      client <- mkClient baseUrl (Just "sk-nc-bad")
      r402 <- getUsage client
      r429 <- listModels client
      r401 <- getModel client "nodecode-cyber-v1"
      pure $ do
        case r402 of
          Left e@(ApiErrorResponse ae) -> do
            expectTrue "isInsufficientBalance" (isInsufficientBalance e)
            expectEq "request id" (Just "req-402") (apiErrorRequestId ae)
            expectEq "refill min_usd" (Just 5.0) (apiErrorRefill ae >>= refillMinUsd)
          other -> Left ("expected 402 ApiErrorResponse, got " ++ show other)
        case r429 of
          Left e -> expectTrue "isRateLimited" (isRateLimited e)
          other  -> Left ("expected 429 error, got " ++ show other)
        case r401 of
          Left e -> expectTrue "isUnauthorized" (isUnauthorized e)
          other  -> Left ("expected 401 error, got " ++ show other)

  st <- readIORef ref
  putStrLn ("Summary: " ++ show (tsPassed st) ++ " passed, " ++ show (tsFailed st) ++ " failed")
  unless (tsFailed st == 0) exitFailure
