{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Nodecode.Types
-- Description : Request and response types for the Nodecode inference API
-- Copyright   : (c) 2026 Foresight Labs
-- License     : MIT
-- Maintainer  : Foresight Labs <hi@nodecode.ai>
--
-- Data models for chat completions, streaming SSE chunks, model catalog and
-- pricing, account usage, and image generation.
--
-- See <https://nodecode.ai/docs/cyber Cyber v1 docs>,
-- <https://nodecode.ai/docs/models model catalog docs>, and
-- <https://nodecode.ai/docs/pricing pricing docs>.
module Nodecode.Types
  ( -- * Roles and messages
    Role (..)
  , roleToText
  , roleFromText
  , Message (..)
  , systemMessage
  , userMessage
  , assistantMessage
  , toolMessage
  , messageReasoningText

    -- * Tool calling and structured output
  , Tool (..)
  , ToolFunction (..)
  , ToolCall (..)
  , ToolCallFunction (..)
  , ResponseFormat (..)
  , StreamOptions (..)

    -- * Chat completions
  , ChatCompletionRequest (..)
  , defaultChatRequest
  , ChatCompletionResponse (..)
  , Choice (..)
  , TokenUsage (..)
  , PromptTokensDetails (..)
  , CompletionTokensDetails (..)
  , firstChoiceContent
  , firstChoiceReasoning

    -- * Streaming chunks
  , ChatCompletionChunk (..)
  , ChunkChoice (..)
  , ChunkDelta (..)
  , deltaReasoningText

    -- * Models and pricing
  , ModelList (..)
  , Model (..)
  , ModelPricing (..)
  , LongContextPricing (..)
  , OnboardingLinks (..)

    -- * Account usage
  , AccountUsage (..)
  , PlanUsage (..)
  , Balance (..)
  , balanceAmount
  , HouseUsage (..)

    -- * Image generation
  , ImageGenerationRequest (..)
  , defaultImageRequest
  , ImageGenerationResponse (..)
  , GeneratedImage (..)
  , decodeImageBytes
  ) where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value
  , object
  , withObject
  , withText
  , (.!=)
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64 as B64
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)

-- | Standard chat message roles.
data Role
  = RoleSystem
  | RoleUser
  | RoleAssistant
  | RoleTool
  | RoleOther Text
  deriving (Eq, Show)

-- | Convert a 'Role' to its wire string.
roleToText :: Role -> Text
roleToText = \case
  RoleSystem    -> "system"
  RoleUser      -> "user"
  RoleAssistant -> "assistant"
  RoleTool      -> "tool"
  RoleOther t   -> t

-- | Parse a wire string into a 'Role'.
roleFromText :: Text -> Role
roleFromText = \case
  "system"    -> RoleSystem
  "user"      -> RoleUser
  "assistant" -> RoleAssistant
  "tool"      -> RoleTool
  other       -> RoleOther other

instance ToJSON Role where
  toJSON = toJSON . roleToText

instance FromJSON Role where
  parseJSON = withText "Role" (pure . roleFromText)

-- | A single turn in a chat completion conversation.
--
-- Cyber v1 is a reasoning model: assistant replies carry thinking in
-- 'msgReasoning' (or 'msgReasoningContent' for OpenAI-compatible proxies) and
-- the final answer in 'msgContent'. Use 'messageReasoningText' to read either.
data Message = Message
  { msgRole             :: Role
  , msgContent          :: Maybe Text
  , msgReasoning        :: Maybe Text
  , msgReasoningContent :: Maybe Text
  , msgName             :: Maybe Text
  , msgToolCallId       :: Maybe Text
  , msgToolCalls        :: Maybe [ToolCall]
  }
  deriving (Eq, Show)

-- | Build a system prompt 'Message'.
systemMessage :: Text -> Message
systemMessage txt = emptyMessage RoleSystem (Just txt)

-- | Build a user prompt 'Message'.
userMessage :: Text -> Message
userMessage txt = emptyMessage RoleUser (Just txt)

-- | Build an assistant 'Message'.
assistantMessage :: Text -> Message
assistantMessage txt = emptyMessage RoleAssistant (Just txt)

-- | Build a tool result 'Message' referencing a prior 'toolCallId'.
toolMessage :: Text -> Text -> Message
toolMessage callId content =
  (emptyMessage RoleTool (Just content))
    { msgToolCallId = Just callId
    }

emptyMessage :: Role -> Maybe Text -> Message
emptyMessage role content =
  Message
    { msgRole = role
    , msgContent = content
    , msgReasoning = Nothing
    , msgReasoningContent = Nothing
    , msgName = Nothing
    , msgToolCallId = Nothing
    , msgToolCalls = Nothing
    }

-- | Return the message reasoning trace, preferring 'msgReasoning' and falling
-- back to 'msgReasoningContent'.
messageReasoningText :: Message -> Maybe Text
messageReasoningText m =
  case nonEmptyText (msgReasoning m) of
    Just r  -> Just r
    Nothing -> nonEmptyText (msgReasoningContent m)

instance ToJSON Message where
  toJSON m =
    object $
      ("role" .= msgRole m)
        : catMaybes
            [ optField "content" (msgContent m)
            , optField "reasoning" (msgReasoning m)
            , optField "reasoning_content" (msgReasoningContent m)
            , optField "name" (msgName m)
            , optField "tool_call_id" (msgToolCallId m)
            , optNonEmptyList "tool_calls" (msgToolCalls m)
            ]

instance FromJSON Message where
  parseJSON = withObject "Message" $ \o ->
    Message
      <$> o .:? "role" .!= RoleAssistant
      <*> o .:? "content"
      <*> o .:? "reasoning"
      <*> o .:? "reasoning_content"
      <*> o .:? "name"
      <*> o .:? "tool_call_id"
      <*> o .:? "tool_calls"

-- | Callable function tool offered to the model.
data Tool = Tool
  { toolType     :: Text
  , toolFunction :: ToolFunction
  }
  deriving (Eq, Show)

instance ToJSON Tool where
  toJSON t =
    object
      [ "type" .= toolType t
      , "function" .= toolFunction t
      ]

instance FromJSON Tool where
  parseJSON = withObject "Tool" $ \o ->
    Tool
      <$> o .:? "type" .!= "function"
      <*> o .: "function"

-- | Function definition inside a 'Tool'.
data ToolFunction = ToolFunction
  { toolFnName        :: Text
  , toolFnDescription :: Maybe Text
  , toolFnParameters  :: Maybe Value
  , toolFnStrict      :: Maybe Bool
  }
  deriving (Eq, Show)

instance ToJSON ToolFunction where
  toJSON f =
    object $
      ("name" .= toolFnName f)
        : catMaybes
            [ optField "description" (toolFnDescription f)
            , optField "parameters" (toolFnParameters f)
            , optField "strict" (toolFnStrict f)
            ]

instance FromJSON ToolFunction where
  parseJSON = withObject "ToolFunction" $ \o ->
    ToolFunction
      <$> o .: "name"
      <*> o .:? "description"
      <*> o .:? "parameters"
      <*> o .:? "strict"

-- | Tool invocation requested by the assistant.
data ToolCall = ToolCall
  { toolCallIndex    :: Maybe Int
  , toolCallId       :: Maybe Text
  , toolCallType     :: Maybe Text
  , toolCallFunction :: ToolCallFunction
  }
  deriving (Eq, Show)

instance ToJSON ToolCall where
  toJSON tc =
    object $
      ("function" .= toolCallFunction tc)
        : catMaybes
            [ optField "index" (toolCallIndex tc)
            , optField "id" (toolCallId tc)
            , optField "type" (toolCallType tc)
            ]

instance FromJSON ToolCall where
  parseJSON = withObject "ToolCall" $ \o ->
    ToolCall
      <$> o .:? "index"
      <*> o .:? "id"
      <*> o .:? "type"
      <*> o .: "function"

-- | Function name and JSON-encoded arguments inside a 'ToolCall'.
data ToolCallFunction = ToolCallFunction
  { toolCallFnName      :: Maybe Text
  , toolCallFnArguments :: Maybe Text
  }
  deriving (Eq, Show)

instance ToJSON ToolCallFunction where
  toJSON f =
    object $
      catMaybes
        [ optField "name" (toolCallFnName f)
        , optField "arguments" (toolCallFnArguments f)
        ]

instance FromJSON ToolCallFunction where
  parseJSON = withObject "ToolCallFunction" $ \o ->
    ToolCallFunction
      <$> o .:? "name"
      <*> o .:? "arguments"

-- | Structured output format configuration for chat completions.
data ResponseFormat = ResponseFormat
  { responseFormatType       :: Text
  , responseFormatJsonSchema :: Maybe Value
  }
  deriving (Eq, Show)

instance ToJSON ResponseFormat where
  toJSON rf =
    object $
      ("type" .= responseFormatType rf)
        : catMaybes [optField "json_schema" (responseFormatJsonSchema rf)]

instance FromJSON ResponseFormat where
  parseJSON = withObject "ResponseFormat" $ \o ->
    ResponseFormat
      <$> o .: "type"
      <*> o .:? "json_schema"

-- | Additional metadata options for SSE streaming.
newtype StreamOptions = StreamOptions
  { streamIncludeUsage :: Bool
  }
  deriving (Eq, Show)

instance ToJSON StreamOptions where
  toJSON so = object ["include_usage" .= streamIncludeUsage so]

instance FromJSON StreamOptions where
  parseJSON = withObject "StreamOptions" $ \o ->
    StreamOptions <$> o .:? "include_usage" .!= False

-- | Request payload for @POST \/v1\/chat\/completions@.
--
-- If 'chatModel' is empty, 'Nodecode.API.createChatCompletion' and
-- 'Nodecode.API.streamChatCompletion' default to @nodecode-cyber-v1@.
-- Because Cyber v1 reasons before answering and @max_tokens@ includes
-- reasoning tokens, allocate sufficient headroom (at least a few hundred
-- tokens) to avoid empty content with @finish_reason: "length"@.
-- See <https://nodecode.ai/docs/cyber>.
data ChatCompletionRequest = ChatCompletionRequest
  { chatModel               :: Text
  , chatMessages            :: [Message]
  , chatMaxTokens           :: Maybe Int
  , chatMaxCompletionTokens :: Maybe Int
  , chatTemperature         :: Maybe Double
  , chatTopP                :: Maybe Double
  , chatStop                :: Maybe [Text]
  , chatTools               :: Maybe [Tool]
  , chatToolChoice          :: Maybe Value
  , chatParallelToolCalls   :: Maybe Bool
  , chatResponseFormat      :: Maybe ResponseFormat
  , chatReasoningEffort     :: Maybe Text
  , chatSeed                :: Maybe Int
  , chatUser                :: Maybe Text
  , chatStream              :: Maybe Bool
  , chatStreamOptions       :: Maybe StreamOptions
  }
  deriving (Eq, Show)

-- | Construct a minimal 'ChatCompletionRequest' defaulting to
-- @nodecode-cyber-v1@.
defaultChatRequest :: [Message] -> ChatCompletionRequest
defaultChatRequest msgs =
  ChatCompletionRequest
    { chatModel = "nodecode-cyber-v1"
    , chatMessages = msgs
    , chatMaxTokens = Nothing
    , chatMaxCompletionTokens = Nothing
    , chatTemperature = Nothing
    , chatTopP = Nothing
    , chatStop = Nothing
    , chatTools = Nothing
    , chatToolChoice = Nothing
    , chatParallelToolCalls = Nothing
    , chatResponseFormat = Nothing
    , chatReasoningEffort = Nothing
    , chatSeed = Nothing
    , chatUser = Nothing
    , chatStream = Nothing
    , chatStreamOptions = Nothing
    }

instance ToJSON ChatCompletionRequest where
  toJSON r =
    object $
      [ "model" .= chatModel r
      , "messages" .= chatMessages r
      ]
        ++ catMaybes
          [ optField "max_tokens" (chatMaxTokens r)
          , optField "max_completion_tokens" (chatMaxCompletionTokens r)
          , optField "temperature" (chatTemperature r)
          , optField "top_p" (chatTopP r)
          , optNonEmptyList "stop" (chatStop r)
          , optNonEmptyList "tools" (chatTools r)
          , optField "tool_choice" (chatToolChoice r)
          , optField "parallel_tool_calls" (chatParallelToolCalls r)
          , optField "response_format" (chatResponseFormat r)
          , optField "reasoning_effort" (chatReasoningEffort r)
          , optField "seed" (chatSeed r)
          , optField "user" (chatUser r)
          , optField "stream" (chatStream r)
          , optField "stream_options" (chatStreamOptions r)
          ]

-- | Non-streaming response from @POST \/v1\/chat\/completions@.
data ChatCompletionResponse = ChatCompletionResponse
  { chatRespId                :: Text
  , chatRespObject            :: Text
  , chatRespCreated           :: Int64
  , chatRespModel             :: Text
  , chatRespSystemFingerprint :: Maybe Text
  , chatRespChoices           :: [Choice]
  , chatRespUsage             :: Maybe TokenUsage
  }
  deriving (Eq, Show)

instance FromJSON ChatCompletionResponse where
  parseJSON = withObject "ChatCompletionResponse" $ \o ->
    ChatCompletionResponse
      <$> o .:? "id" .!= ""
      <*> o .:? "object" .!= "chat.completion"
      <*> o .:? "created" .!= 0
      <*> o .:? "model" .!= ""
      <*> o .:? "system_fingerprint"
      <*> o .:? "choices" .!= []
      <*> o .:? "usage"

-- | Extract the final answer text of the first choice, if present.
firstChoiceContent :: ChatCompletionResponse -> Maybe Text
firstChoiceContent resp =
  case chatRespChoices resp of
    (c : _) -> msgContent (choiceMessage c)
    []      -> Nothing

-- | Extract the reasoning trace of the first choice, if present.
firstChoiceReasoning :: ChatCompletionResponse -> Maybe Text
firstChoiceReasoning resp =
  case chatRespChoices resp of
    (c : _) -> messageReasoningText (choiceMessage c)
    []      -> Nothing

-- | One candidate completion inside a 'ChatCompletionResponse'.
data Choice = Choice
  { choiceIndex        :: Int
  , choiceMessage      :: Message
  , choiceFinishReason :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON Choice where
  parseJSON = withObject "Choice" $ \o ->
    Choice
      <$> o .:? "index" .!= 0
      <*> o .: "message"
      <*> o .:? "finish_reason"

-- | Prompt, cached, reasoning, and completion token counts.
-- See <https://nodecode.ai/docs/pricing> for cached input rates.
data TokenUsage = TokenUsage
  { usagePromptTokens            :: Int
  , usageCompletionTokens        :: Int
  , usageTotalTokens             :: Int
  , usagePromptTokensDetails     :: Maybe PromptTokensDetails
  , usageCompletionTokensDetails :: Maybe CompletionTokensDetails
  }
  deriving (Eq, Show)

instance FromJSON TokenUsage where
  parseJSON = withObject "TokenUsage" $ \o ->
    TokenUsage
      <$> o .:? "prompt_tokens" .!= 0
      <*> o .:? "completion_tokens" .!= 0
      <*> o .:? "total_tokens" .!= 0
      <*> o .:? "prompt_tokens_details"
      <*> o .:? "completion_tokens_details"

-- | Prompt token breakdown, including prefix cache hits.
newtype PromptTokensDetails = PromptTokensDetails
  { promptCachedTokens :: Int
  }
  deriving (Eq, Show)

instance FromJSON PromptTokensDetails where
  parseJSON = withObject "PromptTokensDetails" $ \o ->
    PromptTokensDetails <$> o .:? "cached_tokens" .!= 0

-- | Completion token breakdown, including reasoning tokens.
newtype CompletionTokensDetails = CompletionTokensDetails
  { completionReasoningTokens :: Int
  }
  deriving (Eq, Show)

instance FromJSON CompletionTokensDetails where
  parseJSON = withObject "CompletionTokensDetails" $ \o ->
    CompletionTokensDetails <$> o .:? "reasoning_tokens" .!= 0

-- | One Server-Sent Event chunk from a streaming chat completion.
data ChatCompletionChunk = ChatCompletionChunk
  { chunkId                :: Text
  , chunkObject            :: Text
  , chunkCreated           :: Int64
  , chunkModel             :: Text
  , chunkSystemFingerprint :: Maybe Text
  , chunkChoices           :: [ChunkChoice]
  , chunkUsage             :: Maybe TokenUsage
  }
  deriving (Eq, Show)

instance FromJSON ChatCompletionChunk where
  parseJSON = withObject "ChatCompletionChunk" $ \o ->
    ChatCompletionChunk
      <$> o .:? "id" .!= ""
      <*> o .:? "object" .!= "chat.completion.chunk"
      <*> o .:? "created" .!= 0
      <*> o .:? "model" .!= ""
      <*> o .:? "system_fingerprint"
      <*> o .:? "choices" .!= []
      <*> o .:? "usage"

-- | One incremental choice delta inside a 'ChatCompletionChunk'.
data ChunkChoice = ChunkChoice
  { chunkChoiceIndex        :: Int
  , chunkChoiceDelta        :: ChunkDelta
  , chunkChoiceFinishReason :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON ChunkChoice where
  parseJSON = withObject "ChunkChoice" $ \o ->
    ChunkChoice
      <$> o .:? "index" .!= 0
      <*> o .:? "delta" .!= emptyDelta
      <*> o .:? "finish_reason"
    where
      emptyDelta = ChunkDelta Nothing Nothing Nothing Nothing Nothing

-- | Incremental content, reasoning, or tool-call fragments.
data ChunkDelta = ChunkDelta
  { deltaRole             :: Maybe Role
  , deltaContent          :: Maybe Text
  , deltaReasoning        :: Maybe Text
  , deltaReasoningContent :: Maybe Text
  , deltaToolCalls        :: Maybe [ToolCall]
  }
  deriving (Eq, Show)

instance FromJSON ChunkDelta where
  parseJSON = withObject "ChunkDelta" $ \o ->
    ChunkDelta
      <$> o .:? "role"
      <*> o .:? "content"
      <*> o .:? "reasoning"
      <*> o .:? "reasoning_content"
      <*> o .:? "tool_calls"

-- | Return the incremental reasoning fragment, preferring 'deltaReasoning' and
-- falling back to 'deltaReasoningContent'.
deltaReasoningText :: ChunkDelta -> Maybe Text
deltaReasoningText d =
  case nonEmptyText (deltaReasoning d) of
    Just r  -> Just r
    Nothing -> nonEmptyText (deltaReasoningContent d)

-- | Response from @GET \/v1\/models@.
-- Unauthenticated requests return all public models with live pricing and
-- onboarding discovery URLs. See <https://nodecode.ai/docs/pricing>.
data ModelList = ModelList
  { modelListObject     :: Text
  , modelListData       :: [Model]
  , modelListOnboarding :: Maybe OnboardingLinks
  }
  deriving (Eq, Show)

instance FromJSON ModelList where
  parseJSON = withObject "ModelList" $ \o ->
    ModelList
      <$> o .:? "object" .!= "list"
      <*> o .:? "data" .!= []
      <*> o .:? "onboarding"

-- | One hosted model returned by @GET \/v1\/models@ or @GET \/v1\/models\/{id}@.
data Model = Model
  { modelId              :: Text
  , modelObject          :: Text
  , modelCreated         :: Int64
  , modelOwnedBy         :: Text
  , modelName            :: Maybe Text
  , modelKind            :: Maybe Text
  , modelContextLength   :: Maybe Int
  , modelMaxOutputTokens :: Maybe Int
  , modelPricing         :: Maybe ModelPricing
  }
  deriving (Eq, Show)

instance FromJSON Model where
  parseJSON = withObject "Model" $ \o ->
    Model
      <$> o .: "id"
      <*> o .:? "object" .!= "model"
      <*> o .:? "created" .!= 0
      <*> o .:? "owned_by" .!= ""
      <*> o .:? "name"
      <*> o .:? "kind"
      <*> o .:? "context_length"
      <*> o .:? "max_output_tokens"
      <*> o .:? "pricing"

-- | Live per-million-token or per-image pricing.
data ModelPricing = ModelPricing
  { pricingInputPerMillion       :: Maybe Double
  , pricingCachedInputPerMillion :: Maybe Double
  , pricingOutputPerMillion      :: Maybe Double
  , pricingPerImage              :: Maybe Double
  , pricingCurrency              :: Maybe Text
  , pricingLongContext           :: Maybe LongContextPricing
  }
  deriving (Eq, Show)

instance FromJSON ModelPricing where
  parseJSON = withObject "ModelPricing" $ \o ->
    ModelPricing
      <$> o .:? "input_per_million"
      <*> o .:? "cached_input_per_million"
      <*> o .:? "output_per_million"
      <*> o .:? "per_image"
      <*> o .:? "currency"
      <*> o .:? "long_context"

-- | Cached-input multiplier applied above 'longContextOverTokens'.
data LongContextPricing = LongContextPricing
  { longContextOverTokens       :: Int
  , longContextCachedInputTimes :: Double
  }
  deriving (Eq, Show)

instance FromJSON LongContextPricing where
  parseJSON = withObject "LongContextPricing" $ \o ->
    LongContextPricing
      <$> o .: "over_tokens"
      <*> o .: "cached_input_times"

-- | Agent onboarding discovery links published on unauthenticated @GET \/v1\/models@.
data OnboardingLinks = OnboardingLinks
  { onboardingCoinsUrl     :: Maybe Text
  , onboardingChallengeUrl :: Maybe Text
  , onboardingOrdersUrl    :: Maybe Text
  , onboardingOpenApiUrl   :: Maybe Text
  , onboardingSkillUrl     :: Maybe Text
  , onboardingX402KeyUrl   :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON OnboardingLinks where
  parseJSON = withObject "OnboardingLinks" $ \o ->
    OnboardingLinks
      <$> o .:? "coins_url"
      <*> o .:? "challenge_url"
      <*> o .:? "orders_url"
      <*> o .:? "openapi_url"
      <*> o .:? "skill_url"
      <*> o .:? "x402_key_url"

-- | Response from @GET \/v1\/usage@. Calling @\/v1\/usage@ costs nothing.
data AccountUsage = AccountUsage
  { accountUsageObject  :: Text
  , accountUsagePlan    :: Maybe PlanUsage
  , accountUsageBalance :: [Balance]
  , accountUsagePays    :: Text
  , accountUsageHouse   :: Maybe HouseUsage
  }
  deriving (Eq, Show)

instance FromJSON AccountUsage where
  parseJSON = withObject "AccountUsage" $ \o ->
    AccountUsage
      <$> o .:? "object" .!= "usage"
      <*> o .:? "plan"
      <*> o .:? "balance" .!= []
      <*> o .:? "pays" .!= ""
      <*> o .:? "house"

-- | Active plan request allowance and concurrency utilization.
data PlanUsage = PlanUsage
  { planName     :: Text
  , planLabel    :: Text
  , planRequests :: Int64
  , planCarried  :: Int64
  , planUsed     :: Double
  , planLeft     :: Double
  , planResetsAt :: Text
  , planEndsAt   :: Maybe Text
  , planThreads  :: Word32
  , planRunning  :: Word32
  }
  deriving (Eq, Show)

instance FromJSON PlanUsage where
  parseJSON = withObject "PlanUsage" $ \o ->
    PlanUsage
      <$> o .:? "name" .!= ""
      <*> o .:? "label" .!= ""
      <*> o .:? "requests" .!= 0
      <*> o .:? "carried" .!= 0
      <*> o .:? "used" .!= 0
      <*> o .:? "left" .!= 0
      <*> o .:? "resets_at" .!= ""
      <*> o .:? "ends_at"
      <*> o .:? "threads" .!= 0
      <*> o .:? "running" .!= 0

-- | Prepaid credit balance in one currency, stored in micro-units
-- (@1,000,000@ micros = @1.00@ major currency unit).
data Balance = Balance
  { balanceCurrency :: Text
  , balanceMicros   :: Int64
  }
  deriving (Eq, Show)

instance FromJSON Balance where
  parseJSON = withObject "Balance" $ \o ->
    Balance
      <$> o .: "currency"
      <*> o .: "micros"

-- | Convert a 'Balance' from micro-units into major currency units (USD or EUR).
balanceAmount :: Balance -> Double
balanceAmount b = fromIntegral (balanceMicros b) / 1000000.0

-- | Concurrency limits on house keys.
data HouseUsage = HouseUsage
  { houseThreads :: Word32
  , houseRunning :: Word32
  }
  deriving (Eq, Show)

instance FromJSON HouseUsage where
  parseJSON = withObject "HouseUsage" $ \o ->
    HouseUsage
      <$> o .:? "threads" .!= 0
      <*> o .:? "running" .!= 0

-- | Request payload for @POST \/v1\/images\/generations@.
data ImageGenerationRequest = ImageGenerationRequest
  { imageModel          :: Text
  , imagePrompt         :: Text
  , imageSize           :: Maybe Text
  , imageN              :: Maybe Int
  , imageResponseFormat :: Maybe Text
  , imageSeed           :: Maybe Int
  }
  deriving (Eq, Show)

-- | Construct a default 'ImageGenerationRequest' targeting @nodecode-image-v1@
-- with @response_format = "b64_json"@.
defaultImageRequest :: Text -> ImageGenerationRequest
defaultImageRequest prompt =
  ImageGenerationRequest
    { imageModel = "nodecode-image-v1"
    , imagePrompt = prompt
    , imageSize = Nothing
    , imageN = Nothing
    , imageResponseFormat = Just "b64_json"
    , imageSeed = Nothing
    }

instance ToJSON ImageGenerationRequest where
  toJSON r =
    object $
      [ "model" .= imageModel r
      , "prompt" .= imagePrompt r
      ]
        ++ catMaybes
          [ optField "size" (imageSize r)
          , optField "n" (imageN r)
          , optField "response_format" (imageResponseFormat r)
          , optField "seed" (imageSeed r)
          ]

-- | Response from @POST \/v1\/images\/generations@.
data ImageGenerationResponse = ImageGenerationResponse
  { imageRespCreated :: Int64
  , imageRespData    :: [GeneratedImage]
  }
  deriving (Eq, Show)

instance FromJSON ImageGenerationResponse where
  parseJSON = withObject "ImageGenerationResponse" $ \o ->
    ImageGenerationResponse
      <$> o .:? "created" .!= 0
      <*> o .:? "data" .!= []

-- | One generated image returned by 'Nodecode.API.generateImage'.
data GeneratedImage = GeneratedImage
  { generatedB64Json       :: Maybe Text
  , generatedUrl           :: Maybe Text
  , generatedRevisedPrompt :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON GeneratedImage where
  parseJSON = withObject "GeneratedImage" $ \o ->
    GeneratedImage
      <$> o .:? "b64_json"
      <*> o .:? "url"
      <*> o .:? "revised_prompt"

-- | Base64-decode 'generatedB64Json' into raw image bytes.
decodeImageBytes :: GeneratedImage -> Either Text ByteString
decodeImageBytes img =
  case nonEmptyText (generatedB64Json img) of
    Nothing -> Left "nodecode: image has empty b64_json"
    Just b64 ->
      case B64.decode (TE.encodeUtf8 b64) of
        Left err -> Left ("nodecode: decode image b64_json: " <> T.pack err)
        Right bs -> Right bs

optField :: ToJSON a => Text -> Maybe a -> Maybe Pair
optField _ Nothing  = Nothing
optField k (Just v) = Just (Key.fromText k .= v)

optNonEmptyList :: ToJSON a => Text -> Maybe [a] -> Maybe Pair
optNonEmptyList _ Nothing   = Nothing
optNonEmptyList _ (Just []) = Nothing
optNonEmptyList k (Just xs) = Just (Key.fromText k .= xs)

nonEmptyText :: Maybe Text -> Maybe Text
nonEmptyText Nothing = Nothing
nonEmptyText (Just t)
  | T.null t  = Nothing
  | otherwise = Just t
