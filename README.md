# nodecode-haskell

Lightweight Haskell SDK for the [Nodecode](https://nodecode.ai/) inference API (`https://api.nodecode.ai/v1`), built by Foresight Labs (based in the EU) with an architectural [Zero Data Retention](https://nodecode.ai/zero-data-retention) design.

## Features

- **Chat completions & incremental SSE streaming** for [Cyber v1](https://nodecode.ai/cyber) (`nodecode-cyber-v1`, 1,048,576-token context, tool calling, cached input token usage) and [Decide v1](https://nodecode.ai/docs/models) (`nodecode-decide-v1`).
- **First-class reasoning traces:** reads both `reasoning` and `reasoning_content` fields on non-streaming messages (`messageReasoningText`) and streaming deltas (`deltaReasoningText`).
- **Live model catalog & pricing:** `listModels` and `getModel` work without an API key and decode per-million-token pricing, long-context thresholds, and agent onboarding URLs.
- **Account usage & image generation:** `getUsage` (with `balanceAmount` micro-unit conversion) and `generateImage` (with `decodeImageBytes`).
- **Typed HTTP errors:** `NodecodeError`, `ApiError`, `RefillInfo` for HTTP 402 responses, plus `isInsufficientBalance`, `isRateLimited`, and `isUnauthorized`.

## Installation

Add `nodecode` to `build-depends` in your `.cabal` file:

```cabal
build-depends:
    base >= 4.16 && < 5
  , nodecode ^>= 0.1.0.0
```

## Quickstart

Create an API key at [nodecode.ai/account/keys](https://nodecode.ai/account/keys) and set `NODECODE_API_KEY`.

### Chat completion

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Text.IO as TIO
import Nodecode

main :: IO ()
main = do
  client <- newClientFromEnv
  let req = (defaultChatRequest
        [ userMessage "22/tcp and 8080/tcp are open on an authorized target. What next?"
        ]) { chatMaxTokens = Just 1024 }
  res <- createChatCompletion client req
  case res of
    Left err -> print err
    Right resp -> do
      mapM_ (\r -> TIO.putStrLn ("Reasoning:\n" <> r)) (firstChoiceReasoning resp)
      mapM_ (\c -> TIO.putStrLn ("Answer:\n" <> c)) (firstChoiceContent resp)
```

### Streaming SSE completion

```haskell
_ <- streamChatCompletion client req $ \chunk ->
  mapM_ (\ch -> mapM_ TIO.putStr (deltaContent (chunkChoiceDelta ch))) (chunkChoices chunk)
```

### Public models catalog (no API key required)

```haskell
client <- newClient defaultConfig
models <- listModels client
```

### Handling HTTP 402 refill metadata

```haskell
case res of
  Left err | isInsufficientBalance err ->
    putStrLn "Top up balance at https://nodecode.ai/account/top-up"
  Left err -> print err
  Right resp -> print resp
```

## Documentation

- [Nodecode homepage](https://nodecode.ai/)
- [Cyber v1 overview](https://nodecode.ai/cyber)
- [Cyber v1 API quickstart](https://nodecode.ai/docs/cyber)
- [Model catalog](https://nodecode.ai/docs/models)
- [Pricing and rate limits](https://nodecode.ai/docs/pricing)

## License

MIT. Copyright (c) 2026 Foresight Labs.
