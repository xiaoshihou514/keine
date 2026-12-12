{- | 命令行。默认命令备一次课、打开页面，页面关掉后退出；程序不常驻、不定时，
何时运行交给外部的调度（cron、systemd 定时器、登录脚本等）。
-}
module Keine.Cli (main) where

import Control.Monad (forM_, when)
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
import Keine.Text (tshow)
import Keine.Types
import Keine.Web (serve)
import Luwu qualified as L
import Numeric (showFFloat)
import Options.Applicative qualified as O
import Options.Applicative ((<**>), (<|>))
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

data Command
  = Session Session
  | PlanOnly Int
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
        snap <- snapshot env
        plans <- planFor env snap (maybe config.lessonsPerDay (max 1) run.count)
        results <- prepareBlocking env plans
        forM_ results \case
          Right lesson -> TIO.putStrLn ("备好：" <> lesson.lessonId <> "《" <> lesson.title <> "》")
          Left problem -> TIO.putStrLn ("没有备成：" <> problem)
      serve (if run.open then env else env{config = config{openCommand = ""}})
    PlanOnly n -> do
      snap <- snapshot env
      plans <- planFor env snap n
      forM_ plans \p ->
        TIO.putStrLn $
          slotName p.slot <> "　" <> p.category <> " · " <> p.lens <> " · 难度 " <> num p.difficulty
            <> "（独立 " <> num p.actual <> "，借助支架 " <> num p.potential <> "）\n　　" <> p.reason
    Smoke ref -> smoke env ref
    ShowLearner -> do
      snap <- snapshot env
      let learner = snap.learner
      TIO.putStrLn ("总体：独立 " <> num learner.overall.actual <> "，借助支架 " <> num learner.overall.potential <> "，证据 " <> tshow learner.overall.evidence <> " 条")
      forM_ (Map.toList learner.partBands) \(k, b) -> TIO.putStrLn ("部类 " <> k <> "：" <> num b.actual <> "–" <> num b.potential <> "（" <> tshow b.evidence <> "）")
      forM_ (Map.toList learner.leaves) \(k, b) -> TIO.putStrLn ("分支 " <> k <> "：" <> num b.actual <> "–" <> num b.potential <> "（" <> tshow b.evidence <> "）")
      forM_ (sortOn (Down . snd) [(k, interestMean (leafInterest learner k)) | k <- Map.keys learner.leafLikes]) \(k, m) ->
        TIO.putStrLn ("兴趣 " <> k <> "：" <> num (100 * m) <> "%")
      TIO.putStrLn ("待接续：" <> T.intercalate "、" learner.threads)
      TIO.putStrLn ("今天到期的卡片：" <> tshow (length (dueCards snap.day learner)))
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
