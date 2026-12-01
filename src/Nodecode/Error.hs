{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Nodecode.Error
-- Description : Typed API, transport, and decoding errors for the Nodecode API
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- Structured error types returned by "Nodecode.API". See
-- <https://nodecode.ai/docs/pricing Nodecode pricing> for HTTP 402 and 429
-- semantics, and <https://nodecode.ai/account/top-up account top-up> for
-- manual balance refills.
module Nodecode.Error
  ( NodecodeError (..)
  , ApiError (..)
  , RefillInfo (..)
  , isInsufficientBalance
  , isRateLimited
  , isUnauthorized
  , decodeApiError
  ) where

import Control.Exception (Exception)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (HttpException)

-- | Programmatic refill endpoints returned alongside an HTTP 402
-- @insufficient_balance@ error. Manual top-ups are also available at
-- <https://nodecode.ai/account/top-up>.
data RefillInfo = RefillInfo
  { refillUrl          :: Text
  , refillMethod       :: Text
  , refillAuth         :: Text
  , refillBalanceUrl   :: Maybe Text
  , refillCoinsUrl     :: Maybe Text
  , refillOpenApiUrl   :: Maybe Text
  , refillX402TopupUrl :: Maybe Text
  , refillMinUsd       :: Maybe Double
  }
  deriving (Eq, Show)

instance FromJSON RefillInfo where
  parseJSON = withObject "RefillInfo" $ \o ->
    RefillInfo
      <$> (fromMaybe "" <$> o .:? "url")
      <*> (fromMaybe "" <$> o .:? "method")
      <*> (fromMaybe "" <$> o .:? "auth")
      <*> o .:? "balance_url"
      <*> o .:? "coins_url"
      <*> o .:? "openapi_url"
      <*> o .:? "x402_topup_url"
      <*> o .:? "min_usd"

-- | HTTP 4xx or 5xx error returned by the Nodecode API.
data ApiError = ApiError
  { apiErrorStatusCode :: Int
  , apiErrorType       :: Maybe Text
  , apiErrorCode       :: Maybe Text
  , apiErrorMessage    :: Maybe Text
  , apiErrorParam      :: Maybe Text
  , apiErrorRequestId  :: Maybe Text
  , apiErrorRefill     :: Maybe RefillInfo
  , apiErrorRawBody    :: Text
  }
  deriving (Eq, Show)

-- | All failure modes produced by "Nodecode.API" calls.
data NodecodeError
  = -- | The API responded with a non-2xx HTTP status code.
    ApiErrorResponse ApiError
  | -- | Underlying HTTP transport or TLS error.
    NetworkError HttpException
  | -- | The API returned a 2xx body that could not be decoded.
    DecodeError Text ByteString
  | -- | Invalid caller input (for example, an empty model ID).
    InvalidArgument Text
  deriving (Show)

instance Exception NodecodeError

-- | Returns 'True' if the error is an HTTP 402 response or has code
-- @insufficient_balance@ or @topup_required@.
isInsufficientBalance :: NodecodeError -> Bool
isInsufficientBalance = \case
  ApiErrorResponse err ->
    apiErrorStatusCode err == 402
      || apiErrorCode err == Just "insufficient_balance"
      || apiErrorCode err == Just "topup_required"
  _ -> False

-- | Returns 'True' if the error is an HTTP 429 rate-limit or concurrency response.
isRateLimited :: NodecodeError -> Bool
isRateLimited = \case
  ApiErrorResponse err -> apiErrorStatusCode err == 429
  _ -> False

-- | Returns 'True' if the error is an HTTP 401 authentication failure.
isUnauthorized :: NodecodeError -> Bool
isUnauthorized = \case
  ApiErrorResponse err -> apiErrorStatusCode err == 401
  _ -> False

data NestedEnvelope = NestedEnvelope
  { neType      :: Maybe Text
  , neCode      :: Maybe Text
  , neMessage   :: Maybe Text
  , neParam     :: Maybe Text
  , neRequestId :: Maybe Text
  , neRefill    :: Maybe RefillInfo
  }

instance FromJSON NestedEnvelope where
  parseJSON = withObject "NestedEnvelope" $ \o -> do
    errVal <- o .: "error"
    case errVal of
      Object eo ->
        NestedEnvelope
          <$> eo .:? "type"
          <*> eo .:? "code"
          <*> eo .:? "message"
          <*> eo .:? "param"
          <*> eo .:? "request_id"
          <*> eo .:? "refill"
      _ -> fail "expected object under error"

data FlatEnvelope = FlatEnvelope
  { feError   :: Maybe Text
  , feMessage :: Maybe Text
  }

instance FromJSON FlatEnvelope where
  parseJSON = withObject "FlatEnvelope" $ \o ->
    FlatEnvelope
      <$> o .:? "error"
      <*> o .:? "message"

-- | Decode an HTTP error status, optional @X-Request-Id@ header, and raw body
-- into a structured 'ApiError'.
decodeApiError :: Int -> Maybe ByteString -> ByteString -> ApiError
decodeApiError status hdrReqId body =
  let rawText = T.strip (TE.decodeUtf8Lenient body)
      headerReqId = fmap (T.strip . TE.decodeUtf8Lenient) hdrReqId
      nonEmpty Nothing = Nothing
      nonEmpty (Just t)
        | T.null t  = Nothing
        | otherwise = Just t
   in case eitherDecodeStrict' body of
        Right ne
          | hasNested ne ->
              ApiError
                { apiErrorStatusCode = status
                , apiErrorType = nonEmpty (neType ne)
                , apiErrorCode = nonEmpty (neCode ne)
                , apiErrorMessage = nonEmpty (neMessage ne)
                , apiErrorParam = nonEmpty (neParam ne)
                , apiErrorRequestId =
                    case nonEmpty (neRequestId ne) of
                      Just r  -> Just r
                      Nothing -> nonEmpty headerReqId
                , apiErrorRefill = neRefill ne
                , apiErrorRawBody = rawText
                }
        _ ->
          case eitherDecodeStrict' body of
            Right fe
              | hasFlat fe ->
                  ApiError
                    { apiErrorStatusCode = status
                    , apiErrorType = Nothing
                    , apiErrorCode = nonEmpty (feError fe)
                    , apiErrorMessage =
                        case nonEmpty (feMessage fe) of
                          Just m  -> Just m
                          Nothing -> nonEmpty (feError fe)
                    , apiErrorParam = Nothing
                    , apiErrorRequestId = nonEmpty headerReqId
                    , apiErrorRefill = Nothing
                    , apiErrorRawBody = rawText
                    }
            _ ->
              ApiError
                { apiErrorStatusCode = status
                , apiErrorType = Nothing
                , apiErrorCode = Nothing
                , apiErrorMessage = if BS8.null body then Nothing else nonEmpty (Just rawText)
                , apiErrorParam = Nothing
                , apiErrorRequestId = nonEmpty headerReqId
                , apiErrorRefill = Nothing
                , apiErrorRawBody = rawText
                }
  where
    hasNested ne =
      any (maybe False (not . T.null)) [neMessage ne, neCode ne, neType ne]
    hasFlat fe =
      any (maybe False (not . T.null)) [feError fe, feMessage fe]
