-- |
-- Module      : Nodecode.Client
-- Description : Client configuration and connection management for Nodecode
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- Construct a reusable 'Client' targeting the
-- <https://nodecode.ai/ Nodecode> inference API (@https://api.nodecode.ai/v1@).
-- Manage API keys at <https://nodecode.ai/account/keys>.
module Nodecode.Client
  ( -- * Defaults and model IDs
    defaultBaseUrl
  , defaultEnvApiKey
  , defaultUserAgent
  , modelCyberV1
  , modelDecideV1
  , modelImageV1

    -- * Configuration
  , ClientConfig (..)
  , defaultConfig
  , withApiKey
  , withBaseUrl
  , withUserAgent
  , withTimeoutSeconds

    -- * Client construction
  , Client (..)
  , newClient
  , newClientFromEnv
  , newClientWithManager
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager, managerResponseTimeout, newManager, responseTimeoutMicro)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Environment (lookupEnv)

-- | Production base URL for the Nodecode inference API.
-- See <https://nodecode.ai/docs/cyber>.
defaultBaseUrl :: Text
defaultBaseUrl = "https://api.nodecode.ai/v1"

-- | Default environment variable read by 'newClientFromEnv'.
defaultEnvApiKey :: String
defaultEnvApiKey = "NODECODE_API_KEY"

-- | Default @User-Agent@ header sent with API requests.
defaultUserAgent :: Text
defaultUserAgent = "nodecode-haskell/0.1.0.0"

-- | Nodecode Cyber v1 reasoning model (1,048,576-token context window).
-- See <https://nodecode.ai/cyber>.
modelCyberV1 :: Text
modelCyberV1 = "nodecode-cyber-v1"

-- | Nodecode Decide v1 classifier model (32K context window).
-- See <https://nodecode.ai/docs/models>.
modelDecideV1 :: Text
modelDecideV1 = "nodecode-decide-v1"

-- | Nodecode Image v1 image generation model.
-- See <https://nodecode.ai/docs/models>.
modelImageV1 :: Text
modelImageV1 = "nodecode-image-v1"

-- | Configuration for a 'Client'.
data ClientConfig = ClientConfig
  { cfgApiKey         :: Maybe Text
  , cfgBaseUrl        :: Text
  , cfgUserAgent      :: Text
  , cfgTimeoutSeconds :: Int
  }
  deriving (Eq, Show)

-- | Default configuration targeting 'defaultBaseUrl' with a 300-second
-- response timeout (suitable for deep reasoning turns on Cyber v1) and no
-- API key set. Public endpoints such as 'Nodecode.API.listModels' and
-- 'Nodecode.API.getModel' work without a key.
defaultConfig :: ClientConfig
defaultConfig =
  ClientConfig
    { cfgApiKey = Nothing
    , cfgBaseUrl = defaultBaseUrl
    , cfgUserAgent = defaultUserAgent
    , cfgTimeoutSeconds = 300
    }

-- | Set the bearer API key (@sk-nc-...@). Blank strings clear the key.
withApiKey :: Text -> ClientConfig -> ClientConfig
withApiKey raw cfg =
  let trimmed = T.strip raw
   in cfg { cfgApiKey = if T.null trimmed then Nothing else Just trimmed }

-- | Override 'defaultBaseUrl' (for local proxies, gateways, or tests).
-- Trailing slashes are stripped automatically.
withBaseUrl :: Text -> ClientConfig -> ClientConfig
withBaseUrl raw cfg =
  let trimmed = T.dropWhileEnd (== '/') (T.strip raw)
   in if T.null trimmed then cfg else cfg { cfgBaseUrl = trimmed }

-- | Override the @User-Agent@ header sent with API requests.
withUserAgent :: Text -> ClientConfig -> ClientConfig
withUserAgent raw cfg =
  let trimmed = T.strip raw
   in if T.null trimmed then cfg else cfg { cfgUserAgent = trimmed }

-- | Set the per-request response timeout in seconds (minimum 1 second).
withTimeoutSeconds :: Int -> ClientConfig -> ClientConfig
withTimeoutSeconds secs cfg =
  cfg { cfgTimeoutSeconds = max 1 secs }

-- | Reusable, thread-safe client for the Nodecode API.
data Client = Client
  { clientConfig  :: ClientConfig
  , clientManager :: Manager
  }

-- | Create a new 'Client' with a TLS-enabled 'Manager' configured from
-- 'ClientConfig'.
newClient :: ClientConfig -> IO Client
newClient cfg = do
  let timeoutMicros = max 1 (cfgTimeoutSeconds cfg) * 1000000
      settings =
        tlsManagerSettings
          { managerResponseTimeout = responseTimeoutMicro timeoutMicros
          }
  mgr <- newManager settings
  pure (Client cfg mgr)

-- | Create a 'Client' using 'defaultConfig', reading 'defaultEnvApiKey'
-- (@NODECODE_API_KEY@) from the environment when present.
newClientFromEnv :: IO Client
newClientFromEnv = do
  mKey <- lookupEnv defaultEnvApiKey
  let cfg = maybe defaultConfig (flip withApiKey defaultConfig . T.pack) mKey
  newClient cfg

-- | Create a 'Client' reusing a caller-supplied 'Manager' (for shared
-- connection pools, custom TLS settings, or tests).
newClientWithManager :: Manager -> ClientConfig -> Client
newClientWithManager mgr cfg = Client cfg mgr
