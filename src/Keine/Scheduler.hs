{- | 调度：仿操作系统的多级反馈队列，决定课时分给哪个方向。纯函数。

把每个方向看成一个线程，“占用处理器”就是上一课。公式取自 4.4BSD 的调度器（Pintos 的高级调度器
MLFQS 用的也是它）：

@
priority   = PRI_MAX − recent_cpu / 4 − nice × 2        （取整，限制在 0 到 63）
recent_cpu = (2·load) / (2·load + 1) × recent_cpu       （每天结算一次）
@

* __recent_cpu__：近期的占用。上一课加 'lessonTicks'，同部类的其他分支分摊一部分（'partShare'），
  之后逐日衰减。刚上过的方向优先级下降，歇久了又升回最高的队列，这就是“老化”：不必专门安排探索，
  没上过和很久没上的方向自然排在前面。
* __nice__：由兴趣换算，−20 到 20。喜欢的方向 nice 为负，占用积累到更高才会让出最高的队列，
  所以回来得更勤；不喜欢的方向 nice 为正，要等别的方向都上过才轮到。证据少的时候向中性收缩。
* __load__：明确喜欢的方向数加一。喜欢的方向越多，衰减越慢，占用记得越久：它们之间轮流得更公平，
  合计拿到的课时也随之饱和（一天三课时大约封顶在一课多），不会把探索挤掉。
* __多级队列__：优先级相同的线程在同一个队列里。同一队列里 nice 低的先上，再相同就随机。

与 BSD 不同的地方：

* 时间单位是天，不是秒；BSD 每秒把 nice 加进 recent_cpu，按天的尺度这会让不喜欢的方向永远饿死，
  所以这里的 recent_cpu 只记实际的占用。
* 负载不做滑动平均：就绪的线程数每天变化很小，直接用当前值。重放历史时也用当前的 nice。
* 加了教科书多级反馈队列的“定期提升”：一个方向超过 'boostDays' 天没上，就不看 nice，
  直接提到最高的队列，保证没有方向会被饿死。

分支、地域、时代、视角各是一组独立的队列，用同一套规则；系列课是和分支排在一起的线程，
nice 比它所在的分支更低。
-}
module Keine.Scheduler (
  Queue,
  Thread (..),
  Usage (..),
  priMax,
  niceOf,
  mkQueue,
  priorityIn,
  threadIn,
  pick,
  charge,
  ranking,
  queueLoad,
  boosted,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time (Day, diffDays)
import Keine.Config (SchedulerConfig (..))
import Keine.Learner (Interest (..))
import System.Random (StdGen, randomR)

-- | 最高的优先级。
priMax :: Int
priMax = 63

data Thread = Thread
  { nice :: Int
  , recent :: Double
  -- ^ recent_cpu。
  , idleDays :: Integer
  -- ^ 距上次上课（没上过则距有记录的第一天）多少天。
  }
  deriving stock (Eq, Show)

-- | 一次占用：哪天、哪个线程、多少滴答。
data Usage = Usage
  { day :: Day
  , key :: Text
  , ticks :: Double
  }

data Queue = Queue
  { settings :: SchedulerConfig
  , threads :: Map.Map Text Thread
  , load :: Int
  }

{- | 兴趣换算成 nice。先向中性收缩（各添一份喜欢与不喜欢），再把均值 0 到 1 线性映到 20 到 −20：
一次“很感兴趣”大约是 −9，证据充分的强烈兴趣接近 −16。
-}
niceOf :: Interest -> Int
niceOf (Interest a b) =
  let m = (a + 1) / (a + b + 2)
   in max (-20) (min 20 (round (40 * (0.5 - m))))

{- | 由各线程的 nice 与历史占用建立队列：把占用按天数衰减后累加，得到今天的 recent_cpu。
@epoch@ 是有记录的第一天，从没上过的线程从这一天起算闲置。
-}
mkQueue :: SchedulerConfig -> Day -> Day -> [(Text, Int)] -> [Usage] -> Queue
mkQueue settings epoch today members usages =
  Queue{settings, threads = Map.fromList [(key, thread key n) | (key, n) <- members], load}
 where
  -- 明确喜欢的线程数加一。
  load = 1 + length [() | (_, n) <- members, n <= -6]
  coefficient = decay load
  age u = fromIntegral (max 0 (diffDays today u.day)) :: Double
  recents = Map.fromListWith (+) [(u.key, u.ticks * coefficient ** age u) | u <- usages, u.day <= today]
  -- 分摊来的占用不算“上过课”：只有记满一课的占用才更新上次上课的日子。
  lastRuns = Map.fromListWith max [(u.key, u.day) | u <- usages, u.day <= today, u.ticks >= settings.lessonTicks * 0.99]
  thread key n =
    Thread
      { nice = n
      , recent = Map.findWithDefault 0 key recents
      , idleDays = max 0 (diffDays today (Map.findWithDefault epoch key lastRuns))
      }

-- | 衰减系数：@2·load / (2·load + 1)@。
decay :: Int -> Double
decay load = let l = fromIntegral load :: Double in 2 * l / (2 * l + 1)

queueLoad :: Queue -> Int
queueLoad = (.load)

-- | 闲置得太久，按防饿死的规则提到最高的队列。
boosted :: Queue -> Thread -> Bool
boosted queue thread = thread.idleDays >= fromIntegral queue.settings.boostDays

priorityOf :: Queue -> Thread -> Int
priorityOf queue thread
  | boosted queue thread = priMax
  | otherwise = max 0 (min priMax (truncate (fromIntegral priMax - thread.recent / 4 - fromIntegral thread.nice * 2 :: Double)))

priorityIn :: Queue -> Text -> Int
priorityIn queue key = maybe 0 (priorityOf queue) (Map.lookup key queue.threads)

threadIn :: Queue -> Text -> Maybe Thread
threadIn queue key = Map.lookup key queue.threads

{- | 取优先级最高的线程；同一队列里 nice 低的先上（被提升的按中性算），@prefer@ 为真的再优先
（用来让系列排在同队列的分支前面），仍相同就随机。@eligible@ 筛掉这次不能上的线程。
-}
pick :: StdGen -> (Text -> Bool) -> (Text -> Bool) -> Queue -> Maybe (Text, StdGen)
pick gen eligible prefer queue =
  case sortOn (Down . fst) [(rank key thread, key) | (key, thread) <- Map.toList queue.threads, eligible key] of
    [] -> Nothing
    ranked@((best, _) : _) ->
      let top = [key | (r, key) <- ranked, r == best]
          (i, gen') = randomR (0, length top - 1) gen
       in Just (top !! i, gen')
 where
  rank key thread =
    ( priorityOf queue thread
    , negate (if boosted queue thread then min 0 thread.nice else thread.nice)
    , prefer key
    )

-- | 记一次占用（当天，不衰减），并把闲置天数清零。用于同一天里连续排几课。
charge :: Double -> Text -> Queue -> Queue
charge amount key queue = queue{threads = Map.adjust run key queue.threads}
 where
  run thread =
    Thread
      { nice = thread.nice
      , recent = thread.recent + amount
      , idleDays = if amount >= queue.settings.lessonTicks * 0.99 then 0 else thread.idleDays
      }

-- | 全部线程，优先级高的在前。
ranking :: Queue -> [(Text, Int, Thread)]
ranking queue =
  sortOn (\(key, p, thread) -> (Down p, thread.nice, key)) [(key, priorityOf queue thread, thread) | (key, thread) <- Map.toList queue.threads]
