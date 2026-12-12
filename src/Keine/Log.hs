{- | 运行日志。

写成“操作 + 处理者”：业务代码只调用 'say'、'warn'、'alert'，用 'within' 加上范围；
记录交给 'Log' 里的处理者决定写到哪里。常驻服务的处理者（'newLog'）每行带上本机时刻，
同时写到标准错误与数据目录里的 @keine.log@，并在内存里保留最近的若干行，网页据此显示
备课的进度。多个线程同时写时整行一次写出，不会交错。
-}
module Keine.Log (
  Log,
  Severity (..),
  Entry (..),
  say,
  warn,
  alert,
  within,
  newLog,
  recentLines,
  silent,
) where

import Control.Concurrent.MVar
import Data.ByteString qualified as BS
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime, getZonedTime)
import System.IO (IOMode (..), hFlush, openFile, stderr)

-- | 记录的轻重：一般进展、需要留意（换模型、工具出错）、失败。
data Severity = Info | Warning | Failure
  deriving stock (Eq, Ord, Show)

data Entry = Entry
  { severity :: Severity
  , scope :: [Text]
  , message :: Text
  }
  deriving stock (Show)

data Log = Log
  { scope :: [Text]
  , handler :: Entry -> IO ()
  , recent :: IORef [Text]
  -- ^ 最近的记录，新的在前。
  }

record :: Severity -> Log -> Text -> IO ()
record severity logger message = logger.handler Entry{severity, scope = logger.scope, message}

say, warn, alert :: Log -> Text -> IO ()
say = record Info
warn = record Warning
alert = record Failure

-- | 进入一个范围：之后的记录都带上这个标签。
within :: Text -> Log -> Log
within label logger = Log{scope = logger.scope <> [label], handler = logger.handler, recent = logger.recent}

-- | 写到标准错误并追加到文件，内存里保留最近 200 行。
newLog :: FilePath -> IO Log
newLog path = do
  handle <- openFile path AppendMode
  lock <- newMVar ()
  recent <- newIORef []
  let handler entry = do
        now <- getZonedTime
        let line = format now entry
            bytes = encodeUtf8 (line <> "\n")
        withMVar lock \_ -> do
          BS.hPut stderr bytes
          BS.hPut handle bytes
          hFlush handle
          atomicModifyIORef' recent \xs -> (take 200 (line : xs), ())
  pure Log{scope = [], handler, recent}

-- | 最近的 @n@ 行，按时间先后。
recentLines :: Int -> Log -> IO [Text]
recentLines n logger = reverse . take n <$> readIORef logger.recent

format :: ZonedTime -> Entry -> Text
format now entry =
  T.pack (formatTime defaultTimeLocale "%m-%d %H:%M:%S" now)
    <> " "
    <> tag entry.severity
    <> T.concat ["[" <> s <> "] " | s <- entry.scope]
    <> entry.message
 where
  tag = \case
    Info -> ""
    Warning -> "警告 "
    Failure -> "失败 "

-- | 什么也不写，测试用。
silent :: IO Log
silent = do
  recent <- newIORef []
  pure Log{scope = [], handler = const (pure ()), recent}
