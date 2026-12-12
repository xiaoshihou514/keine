{- | 每日备课：排课、并发备课，以及常驻服务里的定时任务。
-}
module Keine.Daily (
  planFor,
  startPreparation,
  prepareBlocking,
  busy,
  scheduler,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket_, displayException, try)
import Control.Monad (forever, unless, void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), getZonedTime)
import Keine.Config
import Keine.Curate (prepareLesson)
import Keine.Env
import Keine.Log (alert, say, warn, within)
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

{- | 常驻服务的定时任务：每五分钟看一次，过了每天的备课时刻、今天还没有课、也没有在备课时，
排今天的课并开始备课。
-}
scheduler :: Env -> IO ()
scheduler env = when (env.config.dailyHour >= 0) $ forever do
  outcome <- try do
    now <- getZonedTime
    let hour = todHour (localTimeOfDay (zonedTimeToLocalTime now))
    snap <- snapshot env
    running <- atomically (busy env)
    let hasToday = any (\l -> l.day == snap.day) snap.lessons
    when (hour >= env.config.dailyHour && not hasToday && not running) do
      say env.logger "到了每天的备课时刻，今天还没有课，开始排课"
      plans <- planFor env snap env.config.lessonsPerDay
      void (startPreparation env plans)
  case outcome of
    Left (e :: SomeException) -> warn env.logger ("定时任务出错：" <> T.pack (displayException e))
    Right () -> pure ()
  threadDelay (5 * 60 * 1_000_000)
