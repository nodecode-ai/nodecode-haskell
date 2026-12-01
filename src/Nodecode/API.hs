{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Nodecode.API
-- Description : Endpoint functions for the Nodecode inference API
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- High-level HTTP operations for chat completions, incremental SSE streaming,
-- models catalog, account usage, and image generation.
--
-- See <https://nodecode.ai/docs/cyber Cyber v1 API quickstart> for wire
-- formats and <https://nodecode.ai/docs/pricing pricing> for rate and balance
-- details.
module Nodecode.API
  ( createChatCompletion
  , streamChatCompletion
  , listModels
  , getModel
  , getUsage
  , generateImage
  ) where

import Control.Exception (try)
import Data.Aeson (FromJSON, eitherDecodeStrict', encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( BodyReader
  , HttpException
  , Request
  , RequestBody (RequestBodyLBS)
  , brRead
  , method
  , parseRequest
  , requestBody
  , requestHeaders
  , responseBody
  , responseHeaders
  , responseStatus
  , responseTimeout
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Types.Header (Header, hAccept, hAuthorization, hContentType, hUserAgent)
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (urlEncode)
import Nodecode.Client
  ( Client (..)
  , ClientConfig (..)
  , modelCyberV1
  , modelImageV1
  )
import Nodecode.Error (NodecodeError (..), decodeApiError)
import Nodecode.SSE (SseEvent (..), emptySseParser, feedSseBytes, finishSse)
import Nodecode.Types
  ( AccountUsage
  , ChatCompletionChunk
  , ChatCompletionRequest (..)
  , ChatCompletionResponse
  , ImageGenerationRequest (..)
  , ImageGenerationResponse
  , Model
  , ModelList
  , StreamOptions (..)
  )

maxErrorBodyBytes :: Int
maxErrorBodyBytes = 1048576

-- | Send a non-streaming @POST \/v1\/chat\/completions@ request.
--
-- If 'chatModel' is empty, it defaults to 'modelCyberV1'. @stream@ is forced
-- to @False@; use 'streamChatCompletion' for Server-Sent Events.
createChatCompletion
  :: Client
  -> ChatCompletionRequest
  -> IO (Either NodecodeError ChatCompletionResponse)
createChatCompletion client req0 =
  let req =
        req0
          { chatModel = if T.null (T.strip (chatModel req0)) then modelCyberV1 else chatModel req0
          , chatStream = Just False
          }
   in doJsonRequest client "POST" "/chat/completions" (Just (encode req))

-- | Open a streaming @POST \/v1\/chat\/completions@ request and invoke the
-- callback for each decoded 'ChatCompletionChunk' as Server-Sent Events arrive.
--
-- If 'chatModel' is empty, it defaults to 'modelCyberV1'. If
-- 'chatStreamOptions' is 'Nothing', @include_usage = True@ is enabled so the
-- final chunk carries token usage.
streamChatCompletion
  :: Client
  -> ChatCompletionRequest
  -> (ChatCompletionChunk -> IO ())
  -> IO (Either NodecodeError ())
streamChatCompletion client req0 onChunk = do
  let reqPayload =
        req0
          { chatModel = if T.null (T.strip (chatModel req0)) then modelCyberV1 else chatModel req0
          , chatStream = Just True
          , chatStreamOptions =
              case chatStreamOptions req0 of
                Nothing -> Just (StreamOptions True)
                justOpt -> justOpt
          }
  case buildRequest (clientConfig client) "POST" "/chat/completions" (Just (encode reqPayload)) "text/event-stream" of
    Left err -> pure (Left err)
    Right httpReq -> do
      res <- try $ withResponse httpReq (clientManager client) $ \resp -> do
        let code = statusCode (responseStatus resp)
        if code >= 400
          then do
            errBody <- readUpTo maxErrorBodyBytes (responseBody resp)
            let reqId = lookup "x-request-id" (responseHeaders resp)
            pure (Left (ApiErrorResponse (decodeApiError code reqId errBody)))
          else consumeStream (responseBody resp) emptySseParser
      case res of
        Left (httpErr :: HttpException) -> pure (Left (NetworkError httpErr))
        Right outcome                   -> pure outcome
  where
    consumeStream bodyReader parser = do
      chunk <- brRead bodyReader
      if BS.null chunk
        then fmap (const ()) <$> dispatchEvents (finishSse parser)
        else do
          let (events, nextParser) = feedSseBytes parser chunk
          step <- dispatchEvents events
          case step of
            Left err    -> pure (Left err)
            Right True  -> pure (Right ())
            Right False -> consumeStream bodyReader nextParser

    dispatchEvents [] = pure (Right False)
    dispatchEvents (ev : rest) =
      case ev of
        SseDone -> pure (Right True)
        SseData payload ->
          case eitherDecodeStrict' payload of
            Left msg -> pure (Left (DecodeError (T.pack msg) payload))
            Right chunkObj -> do
              onChunk chunkObj
              dispatchEvents rest

-- | Fetch @GET \/v1\/models@ with live pricing and onboarding discovery links.
-- Works with or without an API key and costs nothing.
listModels :: Client -> IO (Either NodecodeError ModelList)
listModels client = doJsonRequest client "GET" "/models" Nothing

-- | Fetch @GET \/v1\/models\/{id}@ for a single model (for example,
-- 'modelCyberV1'). Works with or without an API key and costs nothing.
getModel :: Client -> Text -> IO (Either NodecodeError Model)
getModel client rawId =
  let trimmed = T.strip rawId
   in if T.null trimmed
        then pure (Left (InvalidArgument "nodecode: model ID must not be empty"))
        else
          let encoded = TE.decodeUtf8 (urlEncode True (TE.encodeUtf8 trimmed))
           in doJsonRequest client "GET" ("/models/" <> encoded) Nothing

-- | Fetch @GET \/v1\/usage@ for the configured API key. Costs nothing.
getUsage :: Client -> IO (Either NodecodeError AccountUsage)
getUsage client = doJsonRequest client "GET" "/usage" Nothing

-- | Send @POST \/v1\/images\/generations@ using 'modelImageV1' and
-- @response_format = "b64_json"@ by default.
generateImage
  :: Client
  -> ImageGenerationRequest
  -> IO (Either NodecodeError ImageGenerationResponse)
generateImage client req0 =
  let req =
        req0
          { imageModel = if T.null (T.strip (imageModel req0)) then modelImageV1 else imageModel req0
          , imageResponseFormat =
              case imageResponseFormat req0 of
                Nothing -> Just "b64_json"
                Just rf
                  | T.null (T.strip rf) -> Just "b64_json"
                  | otherwise           -> Just rf
          }
   in doJsonRequest client "POST" "/images/generations" (Just (encode req))

doJsonRequest
  :: FromJSON a
  => Client
  -> ByteString
  -> Text
  -> Maybe LBS.ByteString
  -> IO (Either NodecodeError a)
doJsonRequest client httpMethod path mBody =
  case buildRequest (clientConfig client) httpMethod path mBody "application/json" of
    Left err -> pure (Left err)
    Right httpReq -> do
      res <- try $ withResponse httpReq (clientManager client) $ \resp -> do
        let code = statusCode (responseStatus resp)
        if code >= 400
          then do
            errBody <- readUpTo maxErrorBodyBytes (responseBody resp)
            let reqId = lookup "x-request-id" (responseHeaders resp)
            pure (Left (ApiErrorResponse (decodeApiError code reqId errBody)))
          else do
            rawBody <- readAll (responseBody resp)
            case eitherDecodeStrict' rawBody of
              Left msg  -> pure (Left (DecodeError (T.pack msg) rawBody))
              Right val -> pure (Right val)
      case res of
        Left (httpErr :: HttpException) -> pure (Left (NetworkError httpErr))
        Right outcome                   -> pure outcome

buildRequest
  :: ClientConfig
  -> ByteString
  -> Text
  -> Maybe LBS.ByteString
  -> ByteString
  -> Either NodecodeError Request
buildRequest cfg httpMethod path mBody acceptHeader =
  let fullUrl = T.unpack (cfgBaseUrl cfg <> path)
   in case parseRequest fullUrl of
        Left err -> Left (InvalidArgument ("nodecode: invalid request URL: " <> T.pack (show err)))
        Right baseReq ->
          let headers :: [Header]
              headers =
                catMaybes
                  [ Just (hAccept, acceptHeader)
                  , Just (hUserAgent, TE.encodeUtf8 (cfgUserAgent cfg))
                  , fmap (\k -> (hAuthorization, "Bearer " <> TE.encodeUtf8 k)) (cfgApiKey cfg)
                  , fmap (const (hContentType, "application/json")) mBody
                  ]
              timeoutMicros = max 1 (cfgTimeoutSeconds cfg) * 1000000
              reqWithBody =
                case mBody of
                  Nothing -> baseReq
                  Just b  -> baseReq { requestBody = RequestBodyLBS b }
           in Right $
                reqWithBody
                  { method = httpMethod
                  , requestHeaders = headers
                  , responseTimeout = responseTimeoutMicro timeoutMicros
                  }

readAll :: BodyReader -> IO ByteString
readAll reader = go []
  where
    go acc = do
      chunk <- brRead reader
      if BS.null chunk
        then pure (BS.concat (reverse acc))
        else go (chunk : acc)

readUpTo :: Int -> BodyReader -> IO ByteString
readUpTo limit reader = go 0 []
  where
    go total acc
      | total >= limit = pure (BS.concat (reverse acc))
      | otherwise = do
          chunk <- brRead reader
          if BS.null chunk
            then pure (BS.concat (reverse acc))
            else
              let remaining = limit - total
                  taken = BS.take remaining chunk
               in go (total + BS.length taken) (taken : acc)
