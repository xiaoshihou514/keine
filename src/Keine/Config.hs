{- | 配置文件 @keine.toml@。键一律用下划线风格；写错或多余的键直接报错。
-}
module Keine.Config (
  Config (..),
  LessonConfig (..),
  MentorConfig (..),
  LearnerConfig (..),
  TopicsConfig (..),
  ReviewConfig (..),
  SchedulerConfig (..),
  NewsConfig (..),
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
  , menuSize :: Int
  -- ^ 候选菜单里放几个题目。
  , llm :: LlmConfig
  , lesson :: LessonConfig
  , mentor :: MentorConfig
  , learner :: LearnerConfig
  , topics :: TopicsConfig
  , review :: ReviewConfig
  , scheduler :: SchedulerConfig
  , news :: NewsConfig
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
  , seriesMax :: Int
  -- ^ 一个系列最多几课。
  }
  deriving stock (Show, Generic)

instance FromJSON LearnerConfig where
  parseJSON = genericParseJSON configOptions

-- | 选题（出候选菜单）的设置。
data TopicsConfig = TopicsConfig
  { model :: Maybe Text
  -- ^ 不写时用主模型。
  , thinkingLevel :: Maybe Text
  , maxTurns :: Int
  , timeoutMinutes :: Int
  , searchBudget :: Int
  , readBudget :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON TopicsConfig where
  parseJSON = genericParseJSON configOptions

-- | 审稿的设置：另一个模型核对成稿的难度与事实。
data ReviewConfig = ReviewConfig
  { enabled :: Bool
  , model :: Maybe Text
  -- ^ 不写时用备用模型（与作者不同的模型看得更准）；没有备用模型时用主模型。
  , thinkingLevel :: Maybe Text
  , tolerance :: Double
  -- ^ 审稿人估计的难度与目标相差超过这么多级，就退回修改。
  , maxRounds :: Int
  -- ^ 一课最多审几轮；最后一轮的意见只记录，不再退回。
  , maxTurns :: Int
  , timeoutMinutes :: Int
  , materialChars :: Int
  -- ^ 交给审稿人的材料（作者读过的网页）最多多少个字符。
  }
  deriving stock (Show, Generic)

instance FromJSON ReviewConfig where
  parseJSON = genericParseJSON configOptions

-- | 调度的参数，含义见 "Keine.Scheduler"。
data SchedulerConfig = SchedulerConfig
  { lessonTicks :: Double
  -- ^ 上一课记多少个“时钟滴答”的占用。
  , partShare :: Double
  -- ^ 一个分支上课时，同部类的其他分支分摊多大比例的占用。
  , boostDays :: Int
  -- ^ 一个方向超过这么多天没上，就提到最高的队列（防饿死）。
  , seriesNiceBonus :: Int
  -- ^ 系列比它所在的分支优先多少（nice 值减去这么多）。
  }
  deriving stock (Show, Generic)

instance FromJSON SchedulerConfig where
  parseJSON = genericParseJSON configOptions

-- | 当日新闻的来源：隔壁 aya 出的报纸。
data NewsConfig = NewsConfig
  { ayaOutDir :: Maybe FilePath
  -- ^ aya 的输出目录（里面是按日期命名的目录）；不写则不用新闻。
  , maxHeadlines :: Int
  , maxAgeDays :: Int
  -- ^ 只用这么多天以内的报纸。
  }
  deriving stock (Show, Generic)

instance FromJSON NewsConfig where
  parseJSON = genericParseJSON configOptions

loadConfig :: FilePath -> IO Config
loadConfig path = decodeTomlFile path >>= either fail pure
