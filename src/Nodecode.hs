-- |
-- Module      : Nodecode
-- Description : Official Haskell SDK for the Nodecode inference API
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- Lightweight Haskell client for the <https://nodecode.ai/ Nodecode>
-- inference API (@https://api.nodecode.ai/v1@), operated by Foresight Labs
-- (based in the EU) with an architectural
-- <https://nodecode.ai/zero-data-retention Zero Data Retention> design.
--
-- == Hosted models
--
-- * <https://nodecode.ai/cyber Cyber v1> (@nodecode-cyber-v1@): security
--   reasoning model with a 1,048,576-token context window, tool calling, and
--   cache-optimized input pricing.
-- * <https://nodecode.ai/docs/models Decide v1> (@nodecode-decide-v1@):
--   compact 32K classifier model for structured probability questions.
-- * <https://nodecode.ai/docs/models Image v1> (@nodecode-image-v1@): image
--   generation via @POST \/v1\/images\/generations@.
--
-- == Quickstart
--
-- Create an API key at <https://nodecode.ai/account/keys> and export
-- @NODECODE_API_KEY@:
--
-- @
-- {-\# LANGUAGE OverloadedStrings \#-}
-- module Main where
--
-- import qualified Data.Text.IO as TIO
-- import Nodecode
--
-- main :: IO ()
-- main = do
--   client <- newClientFromEnv
--   let req = (defaultChatRequest [userMessage "22/tcp and 8080/tcp are open. What next?"])
--         { chatMaxTokens = Just 1024 }
--   res <- createChatCompletion client req
--   case res of
--     Left err   -> print err
--     Right resp -> mapM_ TIO.putStrLn (firstChoiceContent resp)
-- @
--
-- == Streaming with reasoning traces
--
-- @
-- _ <- streamChatCompletion client req $ \\chunk ->
--   mapM_ (\\c -> mapM_ TIO.putStr (deltaContent (chunkChoiceDelta c))) (chunkChoices chunk)
-- @
--
-- == Documentation
--
-- * <https://nodecode.ai/docs/cyber Cyber v1 API quickstart>
-- * <https://nodecode.ai/docs/models Model catalog>
-- * <https://nodecode.ai/docs/pricing Pricing and rate limits>
-- * <https://nodecode.ai/account/top-up Balance top-up>
module Nodecode
  ( module Nodecode.Client
  , module Nodecode.API
  , module Nodecode.Types
  , module Nodecode.Error
  ) where

import Nodecode.API
import Nodecode.Client
import Nodecode.Error
import Nodecode.Types
