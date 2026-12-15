{- | 排课：用调度器（"Keine.Scheduler"）决定学哪几个方向、取哪个地域、时代与视角，再按学习者的
水平定难度。纯函数，随机数由调用方给出（只用来在同一队列里抽签）。

四组队列：分支（系列课也排在这一组）、视角、地域、时代。排一课的步骤：

1. 在分支这一组里取优先级最高的线程。同一队列里系列先于分支；同一个分支一天只上一次；
   一天的课里至少留一课给系列以外的方向。有活跃系列的分支由它的系列代表，不再单独排课。
2. 给它配视角；所在部类标了 @situated@ 的，再配地域与时代。分支本身限定了地域或时代的
   （例如“欧洲史”“上古文明”），只在限定的范围里取；否则视角自带时代的（时事解读）用它的。
   系列课沿用上一课的地域与时代。
3. 每排一课就把占用记进各队列，下一课自然会换方向。

排出来的只是方向。具体讲什么题目由选题的智能体决定（"Keine.Topics"），实际涉及的地域与时代
以写课时打的标签为准，占用也按标签记。
-}
module Keine.Planner (
  Queues (..),
  buildQueues,
  planMenu,
  planTopic,
  calibrate,
  seriesKey,
  chainOf,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)
import Keine.Config (SchedulerConfig (..))
import Keine.Learner
import Keine.Scheduler
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Numeric (showFFloat)
import System.Random (StdGen)

data Queues = Queues
  { branches :: Queue
  , lenses :: Queue
  , regions :: Queue
  , eras :: Queue
  }

-- | 系列课在分支队列里的线程名。
seriesKey :: Text -> Text
seriesKey root = "系列:" <> root

-- | 一课所在的那一串课（从第一课到最新一课）。
chainOf :: [Lesson] -> Text -> [Lesson]
chainOf lessons identifier = up identifier <> down identifier
 where
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]
  next = Map.fromListWith (\_ old -> old) [(previous, l) | l <- sortOn (.createdAt) lessons, Just previous <- [l.plan.thread]]
  -- 往前找到第一课（含自己）。
  up i = case Map.lookup i byId of
    Nothing -> []
    Just l -> maybe [] up (l.plan.thread >>= \t -> if Map.member t byId then Just t else Nothing) <> [l]
  down i = case Map.lookup i next of
    Nothing -> []
    Just l -> l : down l.lessonId

-- | 由学习者的兴趣与上过的课建立四组队列。
buildQueues :: SchedulerConfig -> Taxonomy -> Learner -> [Lesson] -> Day -> Queues
buildQueues settings taxonomy learner lessons today =
  Queues
    { branches = mkQueue settings epoch today (branchMembers <> seriesMembers) (concatMap branchUsage lessons)
    , lenses = mkQueue settings epoch today [(f.name, niceOf (lensInterestOf learner f.name)) | f <- taxonomy.lenses] [Usage l.day l.plan.lens ticks | l <- lessons]
    , regions = mkQueue settings epoch today [(f.name, niceOf (regionInterestOf learner f.name)) | f <- taxonomy.regions] (concatMap regionUsage lessons)
    , eras = mkQueue settings epoch today [(f.name, niceOf (eraInterestOf learner f.name)) | f <- taxonomy.eras] [Usage l.day e ticks | l <- lessons, Just e <- [lessonEra l]]
    }
 where
  ticks = settings.lessonTicks
  epoch = minimum (today : [l.day | l <- lessons])
  keys = map categoryKey (categories taxonomy)
  branchNice key = niceOf (leafInterest learner key)
  branchMembers = [(key, branchNice key) | key <- keys]
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]
  seriesMembers =
    [ (seriesKey s.root, max (-20) (branchNice l.plan.category - settings.seriesNiceBonus))
    | s <- learner.series
    , Just l <- [Map.lookup s.root byId]
    ]
  siblings key = let part = (parseCategory key).part in [k | k <- keys, (parseCategory k).part == part, k /= key]
  branchUsage l =
    Usage l.day l.plan.category ticks
      : [Usage l.day k (ticks * settings.partShare) | k <- siblings l.plan.category]
        <> [ Usage l.day (seriesKey first.lessonId) ticks
           | Just _ <- [l.plan.thread]
           , first : _ <- [chainOf lessons l.lessonId]
           ]
  regionUsage l = case lessonRegions l of
    [] -> []
    rs -> [Usage l.day r (ticks / fromIntegral (length rs)) | r <- rs]

{- | 排出 @count@ 个方向，按调度的先后排列。@perDay@ 是一天备几课：排在前面的这几课里，
系列最多占 @perDay − 1@ 课（只备一课时可以是系列）。今天已经上过的分支不再排。
-}
planMenu :: StdGen -> SchedulerConfig -> Taxonomy -> Learner -> [Lesson] -> Day -> Int -> Int -> [Plan]
planMenu gen0 settings taxonomy learner lessons today perDay count = reverse plans
 where
  queues0 = buildQueues settings taxonomy learner lessons today
  usedToday = [l.plan.category | l <- lessons, l.day == today]
  (plans, _, _) = foldl step ([], queues0, gen0) [1 .. count]
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]
  seriesByKey = Map.fromList [(seriesKey s.root, s) | s <- learner.series]
  seriesCap = max 1 (perDay - 1)
  seriesBranches = [l.plan.category | s <- learner.series, Just l <- [Map.lookup s.latest byId]]
  keys = map categoryKey (categories taxonomy)
  siblings key = let part = (parseCategory key).part in [k | k <- keys, (parseCategory k).part == part, k /= key]
  ticks = settings.lessonTicks

  step (done, queues, gen) _ =
    let usedBranches = usedToday <> [p.category | p <- done]
        usedSeries = [t | p <- done, Just t <- [p.thread]]
        seriesSoFar = length usedSeries
        seriesAllowed = length done >= perDay || seriesSoFar < seriesCap
        branchOfSeries s = maybe "" (\l -> l.plan.category) (Map.lookup s.latest byId)
        eligible key = case Map.lookup key seriesByKey of
          Just s -> seriesAllowed && s.latest `notElem` usedSeries && branchOfSeries s `notElem` usedBranches
          Nothing -> key `notElem` usedBranches && key `notElem` seriesBranches
        isSeries key = Map.member key seriesByKey
     in case pick gen eligible isSeries queues.branches of
          Nothing -> (done, queues, gen)
          Just (key, gen1) -> case Map.lookup key seriesByKey >>= \s -> (,) s <$> Map.lookup s.latest byId of
            Just (s, previous) ->
              let category = previous.plan.category
                  priority = priorityIn queues.branches key
                  (lens, lensQueue, gen2) = pickFacet gen1 (const True) queues.lenses
                  charged = chargeBranch category (charge ticks key queues.branches)
                  queues' = Queues{branches = charged, lenses = lensQueue, regions = queues.regions, eras = queues.eras}
                  plan =
                    calibrate learner (Just previous) $
                      blank
                        { slot = Deepen
                        , category
                        , lens
                        , reason = "系列第 " <> tshow (s.size + 1) <> " 课：你读完《" <> previous.title <> "》后表示想继续，这一课接着往下讲。调度优先级 " <> tshow priority <> "。"
                        , thread = Just previous.lessonId
                        , region = listToMaybe (lessonRegions previous)
                        , era = lessonEra previous
                        , priority = Just priority
                        , seriesIndex = Just (s.size + 1)
                        }
               in (plan : done, queues', gen2)
            Nothing ->
              let priority = priorityIn queues.branches key
                  thread = threadIn queues.branches key
                  part = (parseCategory key).part
                  (lens, lensQueue, gen2) = pickFacet gen1 (const True) queues.lenses
                  situated = isSituated taxonomy part
                  within allowed name = maybe True (name `elem`) allowed
                  -- 时代：分支限定的范围优先，其次是视角自带的时代。
                  allowedEras = case erasFor taxonomy key of
                    Just es -> Just es
                    Nothing -> pure <$> (findLens taxonomy lens >>= (.era))
                  (region, regionQueue, gen3)
                    | situated = let (r, q, g) = pickFacet gen2 (within (regionsFor taxonomy key)) queues.regions in (Just r, q, g)
                    | otherwise = (Nothing, queues.regions, gen2)
                  (era, eraQueue, gen4)
                    | situated || allowedEras /= Nothing = let (e, q, g) = pickFacet gen3 (within allowedEras) queues.eras in (Just e, q, g)
                    | otherwise = (Nothing, queues.eras, gen3)
                  liked = maybe False (\t -> t.nice <= -4) thread
                  queues' = Queues{branches = chargeBranch key queues.branches, lenses = lensQueue, regions = regionQueue, eras = eraQueue}
                  plan =
                    calibrate learner Nothing $
                      blank
                        { slot = if liked then Extend else Explore
                        , category = key
                        , lens
                        , reason = branchReason key priority thread queues.branches <> facetReason region era
                        , region
                        , era
                        , priority = Just priority
                        }
               in (plan : done, queues', gen4)

  -- 在一组队列里取一项并记上占用。队列不会为空（分类至少有一个视角；没有地域或时代时返回空名）。
  pickFacet gen allowed queue = case pick gen allowed (const False) queue of
    Just (name, gen') -> (name, charge ticks name queue, gen')
    Nothing -> ("", queue, gen)

  chargeBranch key queue = foldr (charge (ticks * settings.partShare)) (charge ticks key queue) (siblings key)

  branchReason key priority thread queue =
    let category = parseCategory key
        percent = T.pack (showFFloat (Just 0) (100 * interestMean (leafInterest learner key)) "") <> "%"
        taught = Map.findWithDefault 0 key learner.lessonCount
        head' = "调度优先级 " <> tshow priority <> "（最高 " <> tshow priMax <> "）。"
     in head' <> case thread of
          Just t
            | boosted queue t && t.nice > 0 -> "「" <> category.branch <> "」已经 " <> tshow t.idleDays <> " 天没上，按防饿死的规则提到最高的队列。"
            | t.nice <= -4 -> "你对「" <> category.branch <> "」的兴趣估计约 " <> percent <> "，它回到了最高的队列。"
            | taught == 0 && Map.findWithDefault 0 category.part learner.partCount == 0 -> "你还没上过「" <> category.part <> "」部类的课。"
            | taught == 0 -> "「" <> category.branch <> "」还没上过。"
            | otherwise -> "「" <> category.branch <> "」已经 " <> tshow t.idleDays <> " 天没上。"
          Nothing -> ""

  facetReason region era =
    let note what name interest =
          [ what <> "「" <> name <> "」的兴趣估计约 " <> T.pack (showFFloat (Just 0) (100 * interestMean interest) "") <> "%"
          | niceOf interest <= -4
          ]
        notes = concat [note "地域" r (regionInterestOf learner r) | Just r <- [region]] <> concat [note "时代" e (eraInterestOf learner e) | Just e <- [era]]
     in if null notes then "" else "你对" <> T.intercalate "、对" notes <> "。"

-- | 各字段都空着的计划，供记录更新。
blank :: Plan
blank =
  Plan
    { slot = Explore
    , category = ""
    , lens = ""
    , difficulty = 0
    , actual = 0
    , potential = 0
    , reason = ""
    , thread = Nothing
    , topicHint = Nothing
    , region = Nothing
    , era = Nothing
    , pitch = Nothing
    , obscurity = Nothing
    , priority = Nothing
    , seriesIndex = Nothing
    }

{- | 按学习者现在的水平给计划定难度与冷门度。候选题目可能是前一天排的，备课时要重新定一次。
系列课的难度至少比上一课高半级，但不超过潜在水平。
-}
calibrate :: Learner -> Maybe Lesson -> Plan -> Plan
calibrate learner previous plan =
  let band = bandFor learner plan.category
      target = targetDifficulty learner band
      d = case previous of
        Just l -> clampLevel (max target (min (lessonDifficulty l + 0.5) band.potential))
        Nothing -> target
   in Plan
        { slot = plan.slot
        , category = plan.category
        , lens = plan.lens
        , difficulty = d
        , actual = band.actual
        , potential = band.potential
        , reason = plan.reason
        , thread = plan.thread
        , topicHint = plan.topicHint
        , region = plan.region
        , era = plan.era
        , pitch = plan.pitch
        , obscurity = Just learner.obscurity
        , priority = plan.priority
        , seriesIndex = plan.seriesIndex
        }

-- | “点一课”：学习者指定题目与分支。
planTopic :: Taxonomy -> Learner -> Text -> Text -> Text -> Plan
planTopic taxonomy learner key lens topic =
  calibrate learner Nothing $
    blank
      { slot = Extend
      , category = key
      , lens = fromMaybe (maybe "" (.name) (listToMaybe taxonomy.lenses)) ((.name) <$> findLens taxonomy lens)
      , reason = "你点名要学：" <> topic
      , topicHint = Just topic
      }
