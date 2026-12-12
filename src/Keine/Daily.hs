{- | 备课：排课与并发备课。程序不自己定时，什么时候备课由外部的调度决定（例如 cron、systemd 定时器）。
-}
module Keine.Daily (
  planFor,
  startPreparation,
  prepareBlocking,
  busy,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket_, displayException, try)
import Control.Monad (unless, void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Config
import Keine.Curate (prepareLesson)
import Keine.Env
import Keine.Log (alert, say, within)
import Keine.Planner (planDay)
import Keine.Text (tshow)
import Keine.Types
import System.Random (initStdGen)

-- | 为今天再排 @n@ 课：接着今天已有的课往下排，不重复部类与视角。
planFor :: Env -> Snapshot -> Int -> IO [Plan]
planFor env snap n = do
  gen <- initStdGen
  let existing = [l.plan | l <- snap.lessons, l.day == snap.day]
  pure (planDay gen env.taxonomy snap.learner snap.lessons snap.day existing n)

-- | 是否正在备课。
busy :: Env -> STM Bool
busy env = any (\p -> p.status `elem` [Waiting, Working]) . (.preparing) <$> readTVar env.jobs

{- | 在后台开始备课。已经在备课时什么也不做，返回 'False'。
-}
startPreparation :: Env -> [Plan] -> IO Bool
startPreparation env plans = do
  started <- atomically do
    running <- busy env
    unless running (modifyTVar' env.jobs \j -> j{preparing = [Preparing p Waiting | p <- plans]})
    pure (not running)
  when started (void (forkIO (void (prepareBlocking env plans))))
  pure started

-- | 备课并等它完成；各课的进度写进共享状态。
prepareBlocking :: Env -> [Plan] -> IO [Either Text Lesson]
prepareBlocking env plans = do
  let logger = within "备课" env.logger
  atomically (modifyTVar' env.jobs \j -> j{preparing = [Preparing p Waiting | p <- plans]})
  say logger ("开始备 " <> tshow (length plans) <> " 课：" <> T.intercalate "；" [slotName p.slot <> " " <> p.category <> " · " <> p.lens <> " · 难度 " <> tshow p.difficulty | p <- plans])
  snap <- snapshot env
  sem <- newQSem (max 1 env.config.lesson.concurrency)
  results <- forConcurrently (zip [0 :: Int ..] plans) \(k, plan) -> bracket_ (waitQSem sem) (signalQSem sem) do
    setStatus k Working
    outcome <- try (prepareLesson env snap plan)
    let result = case outcome of
          Left (e :: SomeException) -> Left (T.pack (displayException e))
          Right r -> r
    case result of
      Right lesson -> setStatus k (Ready lesson.lessonId) >> say logger ("备好《" <> lesson.title <> "》")
      Left problem -> setStatus k (Failed problem) >> alert logger ("一课没有备成：" <> problem)
    pure result
  say logger "本轮备课结束"
  pure results
 where
  setStatus k status = atomically $ modifyTVar' env.jobs \j ->
    j{preparing = [if i == k then p{status} else p | (i, p) <- zip [0 ..] j.preparing]}
