{- | 命令行。默认命令备一次课、打开页面，页面关掉后退出；程序不常驻、不定时，
何时运行交给外部的调度（cron、systemd 定时器、登录脚本等）。
-}
module Keine.Cli (main) where

import Control.Monad (forM_, void, when)
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Keine.Agent (Run (..), compiled, objectOf, required, runAgent, stopResult, stringField)
import Keine.Config
import Keine.Daily
import Keine.Env
import Keine.Learner
import Keine.Llm (lookupModel)
import Keine.Planner (Queues (..), buildQueues, planMenu)
import Keine.Scheduler (Thread (..), queueLoad, ranking)
import Keine.Store (loadMenu)
import Keine.Text (tshow)
import Keine.Types
import Keine.Web (serve)
import Luwu qualified as L
import Numeric (showFFloat)
import Options.Applicative qualified as O
import Options.Applicative ((<**>), (<|>))
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)
import System.Random (initStdGen)

data Command
  = Session Session
  | PlanOnly Int
  | MakeMenu
  | Smoke (Maybe Text)
  | ShowLearner

-- | 默认命令的选项。
data Session = SessionOptions
  { count :: Maybe Int
  , prepare :: Bool
  , open :: Bool
  }

data Options = Options
  { configPath :: FilePath
  , command :: Command
  }

parser :: O.ParserInfo Options
parser =
  O.info
    (options <**> O.helper)
    (O.fullDesc <> O.progDesc "上白泽慧音：按最近发展区安排每日一课" <> O.header "keine")
 where
  options =
    Options
      <$> O.strOption (O.long "config" <> O.short 'c' <> O.metavar "文件" <> O.value "keine.toml" <> O.showDefault <> O.help "配置文件")
      <*> (O.hsubparser commands <|> (Session <$> runOptions))
  runOptions =
    SessionOptions
      <$> O.optional (O.option O.auto (O.long "count" <> O.short 'n' <> O.metavar "课数" <> O.help "这次备几课，默认取配置的 lessons_per_day"))
      <*> (not <$> O.switch (O.long "no-prepare" <> O.help "不备课，只打开页面（看旧课、补反馈、复习）"))
      <*> (not <$> O.switch (O.long "no-open" <> O.help "不打开浏览器，只打印网址"))
  commands =
    O.command "plan" (O.info (PlanOnly <$> O.option O.auto (O.long "count" <> O.short 'n' <> O.value 3 <> O.showDefault <> O.help "排几课")) (O.progDesc "只排课、不备课：看看今天会学什么、为什么"))
      <> O.command "menu" (O.info (pure MakeMenu) (O.progDesc "现在出一份候选菜单（调度 + 选题），打印出来；不备课"))
      <> O.command "smoke" (O.info (Smoke <$> O.optional (O.strArgument (O.metavar "提供商:模型"))) (O.progDesc "用一次工具调用检查模型接入"))
      <> O.command "learner" (O.info (pure ShowLearner) (O.progDesc "打印学习者模型"))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  opts <- O.execParser parser
  config <- loadConfig opts.configPath
  env <- newEnv config
  case opts.command of
    Session run -> do
      when run.prepare do
        let n = maybe config.lessonsPerDay (max 1) run.count
        -- 取菜单里勾选的题目；没有勾选就按顺序取；没有菜单就先出一份。
        first <- takeFromMenu env Nothing n
        picks <- if null first then makeMenu env >> takeFromMenu env Nothing n else pure first
        snap <- snapshot env
        results <- prepareBlocking env (candidatePlans snap picks)
        forM_ results \case
          Right lesson -> TIO.putStrLn ("备好：" <> lesson.lessonId <> "《" <> lesson.title <> "》")
          Left problem -> TIO.putStrLn ("没有备成：" <> problem)
      -- 备完课出下一份菜单（后台）；只看旧课时，没有可选的候选才出。
      menu <- loadMenu env.store
      let remaining = maybe 0 (\m -> length [c | c <- m.candidates, not c.used]) menu
      when (run.prepare || remaining == 0) (void (refreshMenu env))
      serve (if run.open then env else env{config = config{openCommand = ""}})
    PlanOnly n -> do
      snap <- snapshot env
      gen <- initStdGen
      forM_ (planMenu gen config.scheduler env.taxonomy snap.learner snap.lessons snap.day config.lessonsPerDay n) \p ->
        TIO.putStrLn $
          slotName p.slot <> "　" <> p.category <> maybe "" (" · " <>) p.region <> maybe "" (" · " <>) p.era <> " · " <> p.lens <> " · 难度 " <> num p.difficulty
            <> "（独立 " <> num p.actual <> "，借助支架 " <> num p.potential <> "）\n　　" <> p.reason
    MakeMenu -> do
      menu <- makeMenu env
      forM_ menu.candidates \c ->
        TIO.putStrLn (c.title <> "〔" <> c.familiarity <> "〕\n　　" <> c.plan.category <> maybe "" (" · " <>) c.plan.region <> maybe "" (" · " <>) c.plan.era <> " · " <> c.plan.lens <> "\n　　" <> c.pitch)
    Smoke ref -> smoke env ref
    ShowLearner -> do
      snap <- snapshot env
      let learner = snap.learner
          queues = buildQueues config.scheduler env.taxonomy learner snap.lessons snap.day
          percent likes interestOf = [name <> " " <> num (100 * interestMean (interestOf learner name)) <> "%" | name <- Map.keys likes]
      TIO.putStrLn ("总体：独立 " <> num learner.overall.actual <> "，借助支架 " <> num learner.overall.potential <> "，证据 " <> tshow learner.overall.evidence <> " 条；连续 " <> tshow learner.streak <> "；冷门度 " <> num learner.obscurity)
      forM_ (Map.keys learner.partEvidence) \k -> let b = partBand learner k in TIO.putStrLn ("部类 " <> k <> "：" <> num b.actual <> "–" <> num b.potential <> "（" <> tshow b.evidence <> "）")
      forM_ (sortOn (Down . snd) [(k, interestMean (leafInterest learner k)) | k <- Map.keys learner.leafLikes]) \(k, m) ->
        TIO.putStrLn ("兴趣 " <> k <> "：" <> num (100 * m) <> "%")
      TIO.putStrLn ("地域：" <> T.intercalate "、" (percent learner.regionLikes regionInterestOf))
      TIO.putStrLn ("时代：" <> T.intercalate "、" (percent learner.eraLikes eraInterestOf))
      TIO.putStrLn ("视角：" <> T.intercalate "、" (percent learner.lensLikes lensInterestOf))
      TIO.putStrLn ("主题：" <> T.intercalate "、" [t <> " " <> num (100 * m) <> "%" | (t, m) <- topicInterests learner])
      TIO.putStrLn ("活跃的系列：" <> T.intercalate "、" [s'.root <> "（" <> tshow s'.size <> " 课）" | s' <- learner.series])
      TIO.putStrLn ("今天到期的卡片：" <> tshow (length (dueCards snap.day learner)))
      TIO.putStrLn ("调度（分支队列，负载 " <> tshow (queueLoad queues.branches) <> "）：")
      forM_ (take 12 (ranking queues.branches)) \(k, p, t) ->
        TIO.putStrLn ("  " <> tshow p <> "　" <> k <> "　nice " <> tshow t.nice <> "，占用 " <> num t.recent <> "，闲置 " <> tshow t.idleDays <> " 天")
 where
  num x = T.pack (showFFloat (Just 1) x "")

-- | 检查模型接入：让模型调用一次工具。
smoke :: Env -> Maybe Text -> IO ()
smoke env ref = do
  chosen <- case ref of
    Nothing -> pure env.primary
    Just r -> lookupModel env.llm r >>= maybe (fail ("找不到模型 " <> T.unpack r)) (pure . (r,))
  slot <- newIORef Nothing
  let tool =
        L.agentTool
          "submit_answer"
          "提交答案。"
          (L.jsonParams (objectOf [("answer", required (stringField "答案"))]))
          \_ (SmokeAnswer answer) _ _ -> do
            writeIORef slot (Just answer)
            pure (stopResult "收到。")
  run <- runAgent (runner env Nothing 3 5) "检查" chosen "你是一个简洁的助手。" [compiled tool] "用一句中文说明“最近发展区”是什么，然后用 submit_answer 提交。" "请用 submit_answer 提交。" slot
  case run.value of
    Just answer -> TIO.putStrLn (fst chosen <> " 可用：" <> answer <> "（输入 " <> tshow run.inputTokens <> "，输出 " <> tshow run.outputTokens <> " 词元）")
    Nothing -> TIO.putStrLn (fst chosen <> " 不可用：" <> maybe "没有调用工具" id run.failure) >> exitFailure

newtype SmokeAnswer = SmokeAnswer Text

instance FromJSON SmokeAnswer where
  parseJSON = withObject "SmokeAnswer" \o -> SmokeAnswer <$> o .: "answer"
