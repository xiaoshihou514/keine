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
  -- ^ 0 表示每次随便挑一个空闲端口；指定的端口被占用时也改用空闲端口。
  , lessonsPerDay :: Int
  -- ^ 每次启动备几课。
  , openCommand :: Text
  -- ^ 打开网页的命令，网址作为最后一个参数；写空字符串则只打印网址。
  , waitForDesktop :: Bool
  -- ^ 打开网页前先等桌面会话起来（systemd 的 graphical-session.target）。
  , idleMinutes :: Int
  -- ^ 页面关掉（不再有请求）这么多分钟后退出。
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

-- | 答疑的设置。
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
