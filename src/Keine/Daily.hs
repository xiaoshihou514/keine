{- | 一次运行里的备课流程：从候选菜单取题、并发备课、出下一份菜单。
程序不自己定时，什么时候运行由外部的调度决定（例如 systemd 定时器）。

候选菜单把“选什么”和“写出来”分成两步：

1. 每次备完课，出一份新菜单（"Keine.Topics"），按调度的优先级排好；
2. 学习者可以在页面上勾选，留到下次备，或者当场就备；
3. 下次运行时取勾选的题目；没有勾选（无人值守）就按顺序取前几个；没有菜单就先出一份。

难度不随菜单定死：备课时按学习者当时的水平重新定（'calibrate'），所以勾选之后给的反馈仍然算数。
-}
module Keine.Daily (
  makeMenu,
  refreshMenu,
  takeFromMenu,
  candidatePlans,
  recordChoice,
  startPreparation,
  prepareBlocking,
  busy,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket_, displayException, finally, try)
import Control.Monad (unless, void, when)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Config
import Keine.Curate (prepareLesson)
import Keine.Env
import Keine.Log (alert, say, warn, within)
import Keine.Planner (calibrate, planMenu)
import Keine.Store (appendEvent, loadMenu, modifyMenu, saveMenu)
import Keine.Text (tshow)
import Keine.Topics (proposeMenu)
import Keine.Types
import System.Random (initStdGen)

-- | 出一份新的候选菜单并保存，替换旧的。
makeMenu :: Env -> IO Menu
makeMenu env = do
  let logger = within "选题" env.logger
  snap <- snapshot env
  gen <- initStdGen
  let plans = planMenu gen env.config.scheduler env.taxonomy snap.learner snap.lessons snap.day env.config.lessonsPerDay env.config.menuSize
  say logger ("调度排出 " <> tshow (length plans) <> " 个方向：" <> T.intercalate "；" [describe p | p <- plans])
  menu <- proposeMenu env snap plans
  saveMenu env.store menu
  say logger ("候选菜单：" <> T.intercalate "；" [c.title | c <- menu.candidates])
  pure menu
 where
  describe p =
    slotName p.slot <> " " <> p.category <> maybe "" (" · " <>) p.region <> maybe "" (" · " <>) p.era <> " · " <> p.lens <> maybe "" (\x -> "（优先级 " <> tshow x <> "）") p.priority

-- | 在后台出一份新菜单。已经在出时什么也不做，返回 'False'。
refreshMenu :: Env -> IO Bool
refreshMenu env = do
  started <- atomically do
    jobs <- readTVar env.jobs
    unless jobs.menuBusy (writeTVar env.jobs (setMenuBusy True jobs))
    pure (not jobs.menuBusy)
  when started . void . forkIO $
    ( do
        outcome <- try (makeMenu env)
        case outcome of
          Left (e :: SomeException) -> warn env.logger ("出候选菜单时出错：" <> T.pack (displayException e))
          Right _ -> pure ()
    )
      `finally` atomically (modifyTVar' env.jobs (setMenuBusy False))
  pure started

setMenuBusy :: Bool -> Jobs -> Jobs
setMenuBusy value jobs = Jobs{preparing = jobs.preparing, replying = jobs.replying, rewriting = jobs.rewriting, menuBusy = value}

{- | 从菜单里取这次要备的候选，并标成已用。@wanted@ 给出编号时取这些；否则取勾选过的；
都没有就按顺序取前 @n@ 个。菜单不存在或没有可用的候选时返回空。
-}
takeFromMenu :: Env -> Maybe [Text] -> Int -> IO [Candidate]
takeFromMenu env wanted n = do
  current <- loadMenu env.store
  case current of
    Nothing -> pure []
    Just menu -> do
      let unused = [c | c <- menu.candidates, not c.used]
          chosen = [c | c <- unused, c.candidateId `elem` menu.chosen]
          picks = case wanted of
            Just ids -> [c | c <- unused, c.candidateId `elem` ids]
            Nothing
              | not (null chosen) -> chosen
              | otherwise -> take n unused
          taken = [c.candidateId | c <- picks]
          mark m =
            Menu
              { menuId = m.menuId
              , day = m.day
              , createdAt = m.createdAt
              , candidates = [if c.candidateId `elem` taken then markUsed c else c | c <- m.candidates]
              , chosen = filter (`notElem` taken) m.chosen
              , model = m.model
              }
      unless (null taken) (void (modifyMenu env.store mark))
      pure picks
 where
  markUsed c = Candidate{candidateId = c.candidateId, plan = c.plan, title = c.title, pitch = c.pitch, familiarity = c.familiarity, topics = c.topics, used = True}

-- | 候选变成备课的计划：按学习者现在的水平重新定难度。
candidatePlans :: Snapshot -> [Candidate] -> [Plan]
candidatePlans snap picks =
  [calibrate snap.learner (c.plan.thread >>= (`Map.lookup` snap.lessonMap)) c.plan | c <- picks]

{- | 记下学习者在菜单里的取舍：勾选了哪些、看到了但没选哪些（兴趣的证据），并把勾选的留在菜单里。
-}
recordChoice :: Env -> [Text] -> IO ()
recordChoice env ids = do
  updated <- modifyMenu env.store \m ->
    Menu{menuId = m.menuId, day = m.day, createdAt = m.createdAt, candidates = m.candidates, chosen = [c.candidateId | c <- m.candidates, not c.used, c.candidateId `elem` ids], model = m.model}
  case updated of
    Nothing -> pure ()
    Just menu -> do
      let unused = [c | c <- menu.candidates, not c.used]
          toPick c = Pick{title = c.title, category = c.plan.category, lens = c.plan.lens, region = c.plan.region, era = c.plan.era, topics = c.topics}
      void . appendEvent env.store . EChose $
        Chose
          { menu = menu.menuId
          , picked = [toPick c | c <- unused, c.candidateId `elem` menu.chosen]
          , passed = [toPick c | c <- unused, c.candidateId `notElem` menu.chosen]
          }

-- | 是否正在备课。
busy :: Env -> STM Bool
busy env = any (\p -> p.status `elem` [Waiting, Working]) . (.preparing) <$> readTVar env.jobs

-- | 在后台开始备课。已经在备课时什么也不做，返回 'False'。
startPreparation :: Env -> [Plan] -> IO Bool
startPreparation env plans = do
  started <- atomically do
    running <- busy env
    unless running (modifyTVar' env.jobs (setPreparing [Preparing p Waiting | p <- plans]))
    pure (not running)
  when started (void (forkIO (void (prepareBlocking env plans))))
  pure started

setPreparing :: [Preparing] -> Jobs -> Jobs
setPreparing items jobs = Jobs{preparing = items, replying = jobs.replying, rewriting = jobs.rewriting, menuBusy = jobs.menuBusy}

-- | 备课并等它完成；各课的进度写进共享状态。
prepareBlocking :: Env -> [Plan] -> IO [Either Text Lesson]
prepareBlocking env plans = do
  let logger = within "备课" env.logger
  atomically (modifyTVar' env.jobs (setPreparing [Preparing p Waiting | p <- plans]))
  say logger ("开始备 " <> tshow (length plans) <> " 课：" <> T.intercalate "；" [maybe (p.category <> " · " <> p.lens) id p.topicHint <> "（难度 " <> tshow p.difficulty <> "）" | p <- plans])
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
    setPreparing [if i == k then Preparing p.plan status else p | (i, p) <- zip [0 ..] j.preparing] j
