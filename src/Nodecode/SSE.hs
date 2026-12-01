-- |
-- Module      : Nodecode.SSE
-- Description : Incremental Server-Sent Events parser for streaming completions
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- Pure, chunk-boundary-safe Server-Sent Events (SSE) parser used by
-- 'Nodecode.API.streamChatCompletion'.
module Nodecode.SSE
  ( SseEvent (..)
  , SseParser
  , emptySseParser
  , feedSseBytes
  , finishSse
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8

-- | One decoded SSE event payload.
data SseEvent
  = -- | A @data:@ payload (multi-line @data:@ lines joined with @'\n'@).
    SseData ByteString
  | -- | Terminal @[DONE]@ sentinel.
    SseDone
  deriving (Eq, Show)

-- | Incremental SSE parser state.
data SseParser = SseParser
  { sseLineBuf   :: ByteString
  , sseDataLines :: [ByteString]
  }
  deriving (Eq, Show)

-- | Initial empty SSE parser.
emptySseParser :: SseParser
emptySseParser = SseParser BS.empty []

-- | Feed an arbitrary network byte chunk and return all completed 'SseEvent's
-- in order along with the updated parser state.
feedSseBytes :: SseParser -> ByteString -> ([SseEvent], SseParser)
feedSseBytes parser chunk
  | BS.null chunk = ([], parser)
  | otherwise = go (sseLineBuf parser <> chunk) (sseDataLines parser) []
  where
    go buf accData accEvents =
      case BS8.elemIndex '\n' buf of
        Nothing ->
          (reverse accEvents, SseParser buf accData)
        Just idx ->
          let rawLine = BS.take idx buf
              rest = BS.drop (idx + 1) buf
              line = stripTrailingCR rawLine
              (newEvents, newAccData) = processLine line accData
           in go rest newAccData (reverse newEvents ++ accEvents)

-- | Flush any trailing line or buffered event when the HTTP stream closes.
finishSse :: SseParser -> [SseEvent]
finishSse (SseParser remBuf accData) =
  let (evs1, accData1) =
        if BS.null remBuf
          then ([], accData)
          else processLine (stripTrailingCR remBuf) accData
      evs2 = flushEvent accData1
   in evs1 ++ evs2

processLine :: ByteString -> [ByteString] -> ([SseEvent], [ByteString])
processLine line accData
  | BS.null line =
      (flushEvent accData, [])
  | ":" `BS.isPrefixOf` line =
      ([], accData)
  | Just rest <- BS.stripPrefix "data:" line =
      let payload =
            case BS8.uncons rest of
              Just (' ', afterSpace) -> afterSpace
              _                      -> rest
       in ([], payload : accData)
  | otherwise =
      ([], accData)

flushEvent :: [ByteString] -> [SseEvent]
flushEvent [] = []
flushEvent revLines =
  let payload = BS.intercalate "\n" (reverse revLines)
      trimmed = stripAsciiSpace payload
   in if BS.null trimmed
        then []
        else
          if trimmed == "[DONE]"
            then [SseDone]
            else [SseData payload]

stripTrailingCR :: ByteString -> ByteString
stripTrailingCR bs =
  case BS8.unsnoc bs of
    Just (prefix, '\r') -> prefix
    _                   -> bs

stripAsciiSpace :: ByteString -> ByteString
stripAsciiSpace = BS8.dropWhile isSpace . fst . BS8.spanEnd isSpace
  where
    isSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
