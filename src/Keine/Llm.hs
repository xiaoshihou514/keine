{- | 模型接入：白泽的内置提供商，加上配置里的 OpenAI 兼容反代，再用 luwu-baize 接到陆吾。

模型用“提供商:模型”指明，例如 @google:gemini-4-hydrogen@、@local-proxy:gpt-5.6-luna@。
内置提供商（Google、Anthropic、OpenAI 等）的模型取自白泽编译时嵌入的目录，认证按白泽的规则
从环境变量读取，例如 Google 读 @GEMINI_API_KEY@。反代不在目录里，这里用 'B.chatModelFields'
构造模型；不要求密钥的反代用白泽的无认证补全实现。输出上限、超时与重试交给陆吾的请求设置。
-}
module Keine.Llm (
  LlmConfig (..),
  ProxyConfig (..),
  Llm (..),
  newLlm,
  lookupModel,
  parseThinking,
  modelRefs,
) where

import Keine.Json (configOptions)
import Baize.AI qualified as B
import Baize.Api.OpenAICompletions (openAICompletionsApi, openAICompletionsKeylessApi)
import Baize.ModelSchema (ModelThinkingLevel (..), ThinkingLevel (..))
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), Value (..), genericParseJSON, genericToJSON, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu.Agent.Config (StreamFn)
import Luwu qualified as L
import Luwu.Ai qualified as AI
import Luwu.Baize (streamWithBaize, toLuwuModel)

-- | 一个 OpenAI 兼容的反代：地址、密钥所在的环境变量（不设置时用占位密钥）与它提供的模型。
data ProxyConfig = ProxyConfig
  { proxyId :: Text
  -- ^ 配置里的键为 @id@。
  , baseUrl :: Text
  -- ^ 含 @/v1@。
  , apiKeyEnv :: Maybe Text
  , models :: [ProxyModel]
  , contextWindow :: Int
  }
  deriving stock (Show, Generic)

{- | 反代上的一个模型。配置里可以只写模型编号，也可以写成 @{ id = …, reasoning = true }@：
支持推理的模型会按思考强度发送 @reasoning_effort@，包括 @xhigh@。
-}
data ProxyModel = ProxyModel
  { modelId :: Text
  , reasoning :: Bool
  }
  deriving stock (Show)

instance FromJSON ProxyModel where
  parseJSON (String identifier) = pure (ProxyModel identifier False)
  parseJSON value = withObject "ProxyModel" (\o -> ProxyModel <$> o .: "id" <*> o .:? "reasoning" .!= False) value

instance ToJSON ProxyModel where
  toJSON m = object ["id" .= m.modelId, "reasoning" .= m.reasoning]

proxyOptions :: Options
proxyOptions = configOptions{fieldLabelModifier = \field -> if field == "proxyId" then "id" else fieldLabelModifier configOptions field}

instance FromJSON ProxyConfig where
  parseJSON = genericParseJSON proxyOptions

instance ToJSON ProxyConfig where
  toJSON = genericToJSON proxyOptions

-- | 模型的配置。主模型之外可以给一个备用模型，主模型输出不合格时改用它。
data LlmConfig = LlmConfig
  { proxies :: [ProxyConfig]
  , primaryModel :: Text
  -- ^ “提供商:模型”。
  , fallbackModel :: Maybe Text
  , thinkingLevel :: Maybe Text
  -- ^ 推理模型的思考强度：minimal、low、medium、high 等；不设置时不思考。
  , maxTokens :: Int
  -- ^ 每次回复的输出上限。
  , timeoutMs :: Int
  -- ^ 单次 HTTP 请求的超时。
  , maxRetries :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON LlmConfig where
  parseJSON = genericParseJSON configOptions

instance ToJSON LlmConfig where
  toJSON = genericToJSON configOptions

-- | 准备好的模型接入。
data Llm = Llm
  { config :: LlmConfig
  , models :: B.Models
  , streamFn :: StreamFn
  , thinking :: AI.ThinkingLevel
  , requestOptions :: L.AgentRequestOptions
  -- ^ 交给陆吾 'L.Agent' 的请求设置：输出上限、超时与重试。
  }

-- | 白泽的全部内置提供商，再登记配置里的反代。
newLlm :: LlmConfig -> IO Llm
newLlm config = do
  models <- B.builtinModels B.defaultCreateModelsOptions
  mapM_ (\proxy -> B.setProvider models =<< proxyProvider proxy) config.proxies
  pure
    Llm
      { config
      , models
      , streamFn = streamWithBaize models
      , thinking = maybe AI.Off parseThinking config.thinkingLevel
      , requestOptions =
          L.defaultAgentRequestOptions
            { L.requestMaxTokens = Just config.maxTokens
            , L.requestTimeoutMs = Just config.timeoutMs
            , L.requestMaxRetries = Just config.maxRetries
            }
      }

parseThinking :: Text -> AI.ThinkingLevel
parseThinking = \case
  "minimal" -> AI.Minimal
  "low" -> AI.Low
  "medium" -> AI.Medium
  "high" -> AI.High
  "xhigh" -> AI.XHigh
  "max" -> AI.Max
  _ -> AI.Off

proxyProvider :: ProxyConfig -> IO B.Provider
proxyProvider proxy =
  B.createProvider
    (B.createProviderOptions proxy.proxyId (B.ApiKeyOnly auth) (B.ChatByApi [chat] Map.empty))
      { B.cpName = Just proxy.proxyId
      , B.cpBaseUrl = Just proxy.baseUrl
      , B.cpModels = [B.AnyChat (B.SomeModel (chatModel proxy m)) | m <- proxy.models]
      }
 where
  -- 不要求密钥的反代：keylessAuth 只声明“已配置”，还要显式选白泽的无认证补全实现，请求才不带 Authorization。
  (auth, chat) = case proxy.apiKeyEnv of
    Nothing -> (B.keylessAuth (proxy.proxyId <> "（无需密钥）"), B.someChatApi openAICompletionsKeylessApi)
    Just variable -> (B.envApiKeyAuth (proxy.proxyId <> " 接口密钥") [variable], B.someChatApi openAICompletionsApi)

-- | 反代上的一个聊天模型。支持推理的模型把 xhigh 显式映射为服务接受的字符串，否则白泽会降为 high。
chatModel :: ProxyConfig -> ProxyModel -> B.Model 'B.OpenAICompletions
chatModel proxy ProxyModel{modelId = identifier, reasoning} =
  B.KnownModel
    B.WOpenAICompletions
    Nothing
    (B.chatModelFields identifier proxy.proxyId proxy.baseUrl)
      { B.mfContextWindow = proxy.contextWindow
      , B.mfMaxTokens = 32000
      , B.mfReasoning = reasoning
      , B.mfThinkingLevelMap = if reasoning then Just (Map.fromList [(MTLLevel TLXhigh, Just "xhigh")]) else Nothing
      }

-- | 按“提供商:模型”从白泽集合里取出模型，投影成陆吾的模型。模型编号里可以有斜杠，提供商里不能有冒号。
lookupModel :: Llm -> Text -> IO (Maybe AI.Model)
lookupModel llm ref = case T.breakOn ":" ref of
  (provider, rest) | not (T.null rest) -> fmap toLuwuModel <$> B.getModel llm.models provider (T.drop 1 rest)
  _ -> pure Nothing

-- | 配置里提到的全部模型。
modelRefs :: LlmConfig -> [Text]
modelRefs config = config.primaryModel : maybeToList config.fallbackModel
