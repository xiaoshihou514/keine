{- | 配置文件 @keine.toml@。键一律用下划线风格；写错或多余的键直接报错。
-}
module Keine.Config (
  Config (..),
  LessonConfig (..),
  MentorConfig (..),
  LearnerConfig (..),
  loadConfig,
) where

import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Keine.Json (configOptions)
import Keine.Llm (LlmConfig)
import Keine.Toml (decodeTomlFile)

data Config = Config
  { dataDir :: FilePath
  -- ^ 课程、反馈记录与日志。
  , templatesDir :: FilePath
  -- ^ 网页的 Mustache 模板，每次请求时重新读入，改了不必重新编译。
  , staticDir :: FilePath
  , taxonomyFile :: FilePath
  , pedagogyFile :: FilePath
  -- ^ 教学法说明，放进慧音的系统提示词，改了不必重新编译。
  , listenHost :: Text
  , listenPort :: Int
  , lessonsPerDay :: Int
  , dailyHour :: Int
  -- ^ 每天几点（本机时间）自动备课；负数表示不自动备课。
  , llm :: LlmConfig
  , lesson :: LessonConfig
  , mentor :: MentorConfig
  , learner :: LearnerConfig
  }
  deriving stock (Show, Generic)

instance FromJSON Config where
  parseJSON = genericParseJSON configOptions

-- | 备课的设置。
data LessonConfig = LessonConfig
  { minChars :: Int
  -- ^ 正文（各节合计）最少多少个汉字。
  , maxChars :: Int
  , searchBudget :: Int
  -- ^ 一课最多检索几次。
  , readBudget :: Int
  -- ^ 一课最多细读几个网页或条目。
  , pageChars :: Int
  -- ^ 细读时正文最多保留的字符数。
  , wikipediaLangs :: [Text]
  , newsMarkets :: [Text]
  , maxTurns :: Int
  , timeoutMinutes :: Int
  , concurrency :: Int
  -- ^ 同时备几课。
  , recentTitles :: Int
  -- ^ 提示词里列出最近多少课的标题，避免重复。
  }
  deriving stock (Show, Generic)

instance FromJSON LessonConfig where
  parseJSON = genericParseJSON configOptions

-- | 点评与答疑的设置。
data MentorConfig = MentorConfig
  { model :: Maybe Text
  -- ^ 不写时用主模型。
  , thinkingLevel :: Maybe Text
  , maxTurns :: Int
  , timeoutMinutes :: Int
  , searchBudget :: Int
  -- ^ 答疑时最多检索几次。
  }
  deriving stock (Show, Generic)

instance FromJSON MentorConfig where
  parseJSON = genericParseJSON configOptions

-- | 学习者模型的参数，含义见 "Keine.Learner"。
data LearnerConfig = LearnerConfig
  { initialActual :: Double
  , initialPotential :: Double
  , stretch :: Double
  , rate :: Double
  , interestHalfLifeDays :: Double
  }
  deriving stock (Show, Generic)

instance FromJSON LearnerConfig where
  parseJSON = genericParseJSON configOptions

loadConfig :: FilePath -> IO Config
loadConfig path = decodeTomlFile path >>= either fail pure
