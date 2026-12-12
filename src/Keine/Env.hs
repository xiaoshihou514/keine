-- | 程序的共享环境，以及后台任务（备课、点评、答疑）的进度。
module Keine.Env (
  Env (..),
  Jobs (..),
  Preparing (..),
  PrepStatus (..),
  newEnv,
  today,
  Snapshot (..),
  snapshot,
  runner,
) where

import Control.Concurrent.STM
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (Day, LocalTime (..), ZonedTime (..), getZonedTime)
import Keine.Agent (Runner (..))
import Keine.Config
import Keine.Http (Http, newHttp)
import Keine.Learner (Learner, buildLearner)
import Keine.Llm (Llm (..), LlmConfig (..), lookupModel, newLlm, parseThinking)
import Keine.Log (Log, newLog)
import Keine.Store
import Keine.Taxonomy (Taxonomy, loadTaxonomy)
import Keine.Types
import Luwu.Ai qualified as AI
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- | 正在备的一课的状态。
data PrepStatus = Waiting | Working | Ready Text | Failed Text
  deriving stock (Eq, Show)

data Preparing = Preparing
  { plan :: Plan
  , status :: PrepStatus
  }

data Jobs = Jobs
  { preparing :: [Preparing]
  -- ^ 本轮备课的各课；为空表示没有在备课。
  , critiquing :: Set.Set (Text, Int)
  -- ^ 正在点评的作答：课的编号、第几题。
  , replying :: Set.Set Text
  -- ^ 正在回答提问的课。
  }

data Env = Env
  { config :: Config
  , taxonomy :: Taxonomy
  , store :: Store
  , llm :: Llm
  , http :: Http
  , logger :: Log
  , pedagogy :: Text
  , primary :: (Text, AI.Model)
  , fallback :: Maybe (Text, AI.Model)
  , mentorModel :: (Text, AI.Model)
  , jobs :: TVar Jobs
  }

newEnv :: Config -> IO Env
newEnv config = do
  createDirectoryIfMissing True config.dataDir
  taxonomy <- loadTaxonomy config.taxonomyFile
  store <- openStore config.dataDir
  logger <- newLog (config.dataDir </> "keine.log")
  llm <- newLlm config.llm
  http <- newHttp
  pedagogy <- TIO.readFile config.pedagogyFile
  let find ref = lookupModel llm ref >>= maybe (fail ("找不到模型 " <> T.unpack ref <> "：写成“提供商:模型”，反代的模型要列在 llm.proxies 的 models 里")) (pure . (ref,))
  primary <- find config.llm.primaryModel
  fallback <- traverse find config.llm.fallbackModel
  mentorModel <- maybe (pure primary) find config.mentor.model
  jobs <- newTVarIO (Jobs [] Set.empty Set.empty)
  pure Env{config, taxonomy, store, llm, http, logger, pedagogy, primary, fallback, mentorModel, jobs}

-- | 本机时区的今天。
today :: IO Day
today = localDay . zonedTimeToLocalTime <$> getZonedTime

-- | 某一时刻的全部数据与由此推导的学习者模型。
data Snapshot = Snapshot
  { day :: Day
  , lessons :: [Lesson]
  , events :: [Event]
  , learner :: Learner
  , lessonMap :: Map.Map Text Lesson
  }

snapshot :: Env -> IO Snapshot
snapshot env = do
  day <- today
  lessons <- loadLessons env.store
  events <- loadEvents env.store
  pure
    Snapshot
      { day
      , lessons
      , events
      , learner = buildLearner env.config.learner day lessons events
      , lessonMap = Map.fromList [(l.lessonId, l) | l <- lessons]
      }

-- | 运行智能体的环境。思考强度不写时用模型配置里的。
runner :: Env -> Maybe Text -> Int -> Int -> Runner
runner env thinking turns minutes =
  Runner
    { llm = env.llm
    , logger = env.logger
    , thinking = maybe env.llm.thinking parseThinking thinking
    , turns
    , minutes
    }
