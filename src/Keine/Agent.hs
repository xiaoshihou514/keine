{- | 运行陆吾智能体的公共部件：提示一次、没交卷时催一次、整体有时限、主模型不合格时换备用模型；
以及工具结果与参数模式的写法。备课、点评与答疑都用这里的部件。
-}
module Keine.Agent (
  -- * 运行
  Run (..),
  Runner (..),
  runAgent,
  withFallback,

  -- * 工具
  compiled,
  textResult,
  stopResult,
  problemsResult,
  stringField,
  intField,
  choice,
  objectOf,
  arrayOf,
  required,
  optional,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forever, when)
import Data.Aeson (Key, Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Void (Void)
import Keine.Llm (Llm (..))
import Keine.Log (Log, alert, say, warn, within)
import Keine.Text (cleanText, tshow)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Ai qualified as AI
import Luwu.Schema.Builders qualified as S
import System.Timeout (timeout)

-- | 一次智能体运行的结果。
data Run a = Run
  { value :: Maybe a
  , modelName :: Text
  , inputTokens :: Int
  , outputTokens :: Int
  , failure :: Maybe Text
  }

-- | 运行所需的环境：模型接入、日志与限制。
data Runner = Runner
  { llm :: Llm
  , logger :: Log
  , thinking :: AI.ThinkingLevel
  , turns :: Int
  , minutes :: Int
  }

{- | 运行一次智能体：提示一次；交卷工具没有写入 @slot@ 时再催一次（只给两轮）。整体有时限。
-}
runAgent :: Runner -> Text -> (Text, AI.Model) -> Text -> [LT.SomeTool] -> Text -> Text -> IORef (Maybe a) -> IO (Run a)
runAgent runner label (name, model) system tools prompt nudge slot = do
  let options :: L.AgentOptions Void
      options =
        (L.defaultOptions runner.llm.streamFn)
          { L.initialState =
              L.emptyInitialState
                { L.initialSystemPrompt = Just system
                , L.initialModel = Just model
                , L.initialTools = Just tools
                , L.initialThinkingLevel = Just runner.thinking
                }
          }
  agent <- L.newAgentWithRequestOptions runner.llm.requestOptions options
  L.setTurnLimit agent (Just runner.turns)
  let logger = within label runner.logger
  pulse <- newPulse
  _ <- L.subscribe agent (logEvent logger pulse)
  say logger ("开始，模型 " <> name)
  outcome <- withAsync (heartbeat logger pulse) \_ -> try . timeout (runner.minutes * 60 * 1_000_000) $ do
    L.prompt agent (L.TextPrompt prompt [])
    submitted <- readIORef slot
    when (isNothing submitted) do
      L.setTurnLimit agent (Just 2)
      warn logger "没有交卷，催一次"
      L.prompt agent (L.TextPrompt nudge [])
  state <- L.agentState agent
  value <- readIORef slot
  let usages = [message.usage | AI.MAssistant message <- state.messages]
      problem = case outcome of
        Left (exception :: SomeException) -> Just (T.pack (displayException exception))
        Right Nothing -> Just "超时"
        Right (Just ()) -> state.errorMessage
  case (problem, value) of
    (Just why, Nothing) -> alert logger ("结束：" <> why)
    (Nothing, Nothing) -> alert logger "结束：没有交卷"
    _ -> say logger "结束"
  pure
    Run
      { value
      , modelName = name
      , inputTokens = sum [u.input + u.cacheRead | u <- usages]
      , outputTokens = sum [u.output | u <- usages]
      , failure = problem
      }

-- | 先用主模型；没有交卷时换备用模型重跑。
withFallback :: Log -> (Text, AI.Model) -> Maybe (Text, AI.Model) -> ((Text, AI.Model) -> IO (Run a)) -> IO (Run a)
withFallback logger primary fallback attempt = do
  first <- attempt primary
  case (first.value, fallback) of
    (Nothing, Just backup) -> do
      warn logger (fst primary <> " 没有交卷（" <> maybe "原因不明" id first.failure <> "），改用 " <> fst backup)
      second <- attempt backup
      pure
        Run
          { value = second.value
          , modelName = second.modelName
          , inputTokens = first.inputTokens + second.inputTokens
          , outputTokens = first.outputTokens + second.outputTokens
          , failure = second.failure
          }
    _ -> pure first

-- | 心跳用的状态：上次写日志的时刻、此后收到的流式片段数、当前是第几轮。
data Pulse = Pulse
  { lastLine :: IORef UTCTime
  , chunks :: IORef Int
  , turn :: IORef Int
  }

newPulse :: IO Pulse
newPulse = Pulse <$> (newIORef =<< getCurrentTime) <*> newIORef 0 <*> newIORef 0

logLine :: Log -> Pulse -> (Log -> Text -> IO ()) -> Text -> IO ()
logLine logger pulse level line = do
  level logger line
  writeIORef pulse.lastLine =<< getCurrentTime

-- | 一分钟没有新日志时写一行，说明模型是在生成，还是没有动静（排队、思考或重试）。
heartbeat :: Log -> Pulse -> IO ()
heartbeat logger pulse = forever do
  threadDelay 15_000_000
  now <- getCurrentTime
  last' <- readIORef pulse.lastLine
  let quiet = round (diffUTCTime now last') :: Int
  when (quiet >= 60) do
    received <- atomicModifyIORef' pulse.chunks (0,)
    round' <- readIORef pulse.turn
    logLine logger pulse say $
      "第 " <> tshow round' <> " 轮："
        <> if received > 0
          then "模型正在写，过去 " <> tshow quiet <> " 秒收到 " <> tshow received <> " 段输出"
          else "已经 " <> tshow quiet <> " 秒没有收到输出（可能在排队、思考或重试）"

logEvent :: Log -> Pulse -> L.AgentListener Void
logEvent logger pulse event _ = case event of
  L.TurnStart -> do
    n <- atomicModifyIORef' pulse.turn (\k -> (k + 1, k + 1))
    logLine logger pulse say ("第 " <> tshow n <> " 轮：请求模型")
  L.MessageUpdate{} -> atomicModifyIORef' pulse.chunks (\k -> (k + 1, ()))
  L.ToolExecutionStart _ tool arguments -> logLine logger pulse say ("调用 " <> tool <> "（" <> describeArguments arguments <> "）")
  L.ToolExecutionEnd _ tool result isError _
    | isError -> logLine logger pulse warn (tool <> " 出错：" <> T.take 300 (AI.contentText " " result.content))
  L.TurnEnd message _ ->
    logLine logger pulse (if isJust message.errorMessage then warn else say) . T.concat $
      [ "一轮结束：耗时 "
      , maybe "?" (\d -> tshow (d.milliseconds `div` 1000)) message.durationMs
      , " 秒，输入 " <> tshow (message.usage.input + message.usage.cacheRead)
      , "，输出 " <> tshow message.usage.output <> " 词元"
      , maybe "" (\problem -> "，模型出错：" <> T.take 200 problem) message.errorMessage
      ]
  _ -> pure ()

-- | 工具参数写成“键=值”：文字截到 40 个字，数组只写项数，对象只写字段数。
describeArguments :: Value -> Text
describeArguments = \case
  Object fields -> T.intercalate "，" [Key.toText key <> "=" <> brief value | (key, value) <- KeyMap.toList fields]
  value -> brief value
 where
  brief = \case
    String text -> let cleaned = cleanText text in if T.length cleaned > 40 then T.take 40 cleaned <> "…" else cleaned
    Array values -> tshow (length values) <> " 项"
    Object fields -> tshow (KeyMap.size fields) <> " 个字段"
    Number n -> T.pack (show n)
    Bool b -> if b then "是" else "否"
    Null -> "空"

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

compiled :: LT.AgentTool p -> LT.SomeTool
compiled tool = either (error . ("工具的参数模式有误：" <>) . show) id (LT.compileTool tool)

textResult :: Text -> LT.ToolResult
textResult text = LT.toolResult [AI.mkText text]

-- | 交卷成功：结果带上结束提示，同一批工具都结束时循环不再请求模型。
stopResult :: Text -> LT.ToolResult
stopResult = LT.terminating . textResult

problemsResult :: [Text] -> LT.ToolResult
problemsResult problems = LT.errorToolResult ("没有通过检查，请改正后重新提交：\n" <> T.unlines (map ("- " <>) problems))

annotated :: Text -> S.Annotations
annotated text = S.defaultAnnotations{S.description = Just text}

stringField :: Text -> Value
stringField = S.strDesc

choice :: [Text] -> Text -> Value
choice options text = S.enumOf (map String options) (annotated text)

objectOf :: [(Key, S.Property)] -> Value
objectOf properties = S.obj properties S.defaultObjectOptions

required :: Value -> S.Property
required = S.Required

optional :: Value -> S.Property
optional = S.Optional

arrayOf :: Value -> Int -> Int -> Text -> Value
arrayOf element least most text =
  S.arr element S.defaultArrOptions{S.arrAnnotations = annotated text, S.minItems = Just least, S.maxItems = Just most}

intField :: Text -> Int -> Int -> Value
intField text low high =
  S.int
    S.defaultNumberOptions
      { S.numberAnnotations = annotated text
      , S.minimum = Just (fromIntegral low)
      , S.maximum = Just (fromIntegral high)
      }
