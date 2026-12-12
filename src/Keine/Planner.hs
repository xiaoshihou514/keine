{- | 排课：决定今天学哪几个方向、从什么角度、多难。纯函数，随机数由调用方给出。

一天的课按角色轮流安排：深入、拓展、探索、拓展、探索……

* __深入__：有“想深入”的课时接着讲（同一分支，难度至少高半级）；没有时退为拓展；
* __拓展__：对每个分支从兴趣的贝塔分布里抽一个数，取最大的（汤普森抽样）。最近两天上过的分支打折，
  同一天不重复部类；
* __探索__：按“上过的课越少越容易被选中”挑部类，再挑其中上得最少的分支；难度比目标稍低，
  因为是陌生领域。

视角也用汤普森抽样，同一天尽量不重复。冷启动时所有兴趣都是均匀先验，课表就是在各部类间均匀地随机抽取，
不预设任何偏好。
-}
module Keine.Planner (
  planDay,
  planTopic,
  sampleBeta,
) where

import Data.List (maximumBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, addDays)
import Keine.Learner
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Numeric (showFFloat)
import System.Random (StdGen, randomR)

{- | 再排 @n@ 课。@lessons@ 是全部已有的课（用来接续与避免重复），@existing@ 是今天已经排过的课，
新排的课接着它们的角色往下轮，也不与它们重复部类与视角。
-}
planDay :: StdGen -> Taxonomy -> Learner -> [Lesson] -> Day -> [Plan] -> Int -> [Plan]
planDay gen0 taxonomy learner lessons today existing n = drop (length existing) (reverse plans)
 where
  total = length existing + n
  continuedToday = [t | p <- existing, Just t <- [p.thread]]
  (plans, _, _) = foldl' (\acc _ -> let (done, g, ts) = acc in step (done, g, ts) (nextRole done ts)) (reverse existing, gen0, filter (`notElem` continuedToday) learner.threads) [1 .. n]
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]

  -- 有待接续的课时先排深入（一天不超过一半）；其余在拓展与探索之间交替，拓展先行。
  nextRole done threads =
    let count r = length [p | p <- done, p.slot == r]
     in if any (`Map.member` byId) threads && count Deepen < max 1 (total `div` 2)
          then Deepen
          else if count Extend <= count Explore then Extend else Explore

  step (done, gen, threads) role =
    let usedParts = [(parseCategory p.category).part | p <- done]
        usedLenses = [p.lens | p <- done]
        usedCategories = [p.category | p <- done]
     in case role of
          Deepen
            | (previous : rest) <- [t | t <- threads, Map.member t byId] ->
                let l = byId Map.! previous
                    (lens, gen') = pickLens gen usedLenses
                    band = bandFor learner l.plan.category
                    d = clampLevel (max (targetDifficulty learner band) (min (l.plan.difficulty + 0.5) band.potential))
                    plan =
                      Plan
                        { slot = Deepen
                        , category = l.plan.category
                        , lens
                        , difficulty = d
                        , actual = band.actual
                        , potential = band.potential
                        , reason = "你读完《" <> l.title <> "》后点了“想深入”，这一课接着往下讲。"
                        , thread = Just previous
                        , topicHint = Nothing
                        }
                 in (plan : done, gen', rest)
          Explore ->
            let (key, gen1) = pickUnfamiliar gen usedParts usedCategories
                (lens, gen2) = pickLens gen1 usedLenses
                band = bandFor learner key
                gap = band.potential - band.actual
                d = clampLevel (fromIntegral (round ((band.actual + 0.35 * gap) * 2) :: Int) / 2)
                part = (parseCategory key).part
                count = Map.findWithDefault 0 part learner.partCount
                reason =
                  if count == 0
                    then "你还没有上过「" <> part <> "」部类的课。去陌生的地方看看，难度比平时稍低。"
                    else "你在「" <> part <> "」部类只上过 " <> tshow count <> " 课，比其他部类少。难度比平时稍低。"
             in (mkPlan Explore key lens d band reason : done, gen2, threads)
          _ ->
            let (key, gen1) = pickInteresting gen usedParts usedCategories
                (lens, gen2) = pickLens gen1 usedLenses
                band = bandFor learner key
             in (mkPlan Extend key lens (targetDifficulty learner band) band (extendReason key) : done, gen2, threads)

  mkPlan slot key lens d band reason =
    Plan
      { slot
      , category = key
      , lens
      , difficulty = d
      , actual = band.actual
      , potential = band.potential
      , reason
      , thread = Nothing
      , topicHint = Nothing
      }

  allKeys = map categoryKey (categories taxonomy)

  recentlySeen key = case Map.lookup key learner.lastSeen of
    Just day -> day >= addDays (-2) today
    Nothing -> False

  -- 汤普森抽样：每个分支从兴趣分布里抽一个数，最近上过的打折，同一天不重复部类。
  pickInteresting gen usedParts usedCategories =
    let candidates = [k | k <- allKeys, k `notElem` usedCategories, (parseCategory k).part `notElem` usedParts]
        pool = if null candidates then allKeys else candidates
        (scored, gen') = foldl' (\(acc, g) k -> let (x, g') = sampleInterest g (leafInterest learner k) in ((k, x * (if recentlySeen k then 0.5 else 1)) : acc, g')) ([], gen) pool
     in (fst (maximumBy (comparing snd) scored), gen')

  -- 部类的权重与上过的课数成反比；再取其中上得最少的分支，并列时随机。
  pickUnfamiliar gen usedParts usedCategories =
    let partsAll = [p.name | p <- taxonomy.parts]
        partPool = case filter (`notElem` usedParts) partsAll of
          [] -> partsAll
          xs -> xs
        weightOf p = 1 / (1 + fromIntegral (Map.findWithDefault 0 p learner.partCount)) ** 1.5 :: Double
        (part, gen1) = weighted gen [(p, weightOf p) | p <- partPool]
        branches = [k | k <- allKeys, (parseCategory k).part == part, k `notElem` usedCategories]
        leastCount = minimum (maxBound : [count k | k <- branches])
        count k = Map.findWithDefault 0 k learner.lessonCount :: Int
        fewest = [k | k <- branches, count k == leastCount]
        (i, gen2) = randomR (0, max 0 (length fewest - 1)) gen1
     in case fewest of
          [] -> pickInteresting gen usedParts usedCategories
          _ -> (fewest !! i, gen2)

  pickLens gen usedLenses =
    let names = [l.name | l <- taxonomy.lenses]
        pool = case filter (`notElem` usedLenses) names of
          [] -> names
          xs -> xs
        (scored, gen') = foldl' (\(acc, g) name -> let (x, g') = sampleInterest g (lensInterestOf learner name) in ((name, x) : acc, g')) ([], gen) pool
     in (fst (maximumBy (comparing snd) scored), gen')

  extendReason key =
    let Interest a b = leafInterest learner key
        part = (parseCategory key).part
        leafEvidence = Map.findWithDefault (Interest 0 0) key learner.leafLikes
        partEvidence = Map.findWithDefault (Interest 0 0) part learner.partLikes
        percent x = T.pack (showFFloat (Just 0) (100 * x) "") <> "%"
     in if leafEvidence.liked + leafEvidence.disliked > 0.3
          then "按你过去的反馈，对「" <> (parseCategory key).branch <> "」的兴趣估计约为 " <> percent (a / (a + b)) <> "，本次抽样排在最前。"
          else
            if partEvidence.liked + partEvidence.disliked > 0.3
              then "你还没上过这个分支，但对「" <> part <> "」部类的兴趣估计约为 " <> percent (interestMean (partInterestOf learner part)) <> "。"
              else "还没有足够的反馈判断你对这个方向的兴趣，先随机抽取一个。"

-- | “点一课”：学习者指定题目，由模型判断分支；这里先给出难度与理由，分支由调用方确定。
planTopic :: Taxonomy -> Learner -> Text -> Text -> Text -> Plan
planTopic taxonomy learner key lens topic =
  let band = bandFor learner key
      lens' = fromMaybe (maybe "" (.name) (safeHead taxonomy.lenses)) (fmap (.name) (findLens taxonomy lens))
   in Plan
        { slot = Deepen
        , category = key
        , lens = lens'
        , difficulty = targetDifficulty learner band
        , actual = band.actual
        , potential = band.potential
        , reason = "你点名要学：" <> topic
        , thread = Nothing
        , topicHint = Just topic
        }
 where
  safeHead = \case
    x : _ -> Just x
    [] -> Nothing

-- | 按权重抽一项。
weighted :: StdGen -> [(a, Double)] -> (a, StdGen)
weighted gen items =
  let total = sum (map snd items)
      (x, gen') = randomR (0, total) gen
      go _ [(a, _)] = a
      go acc ((a, w) : rest) = if acc + w >= x then a else go (acc + w) rest
      go _ [] = error "weighted：空列表"
   in (go 0 items, gen')

sampleInterest :: StdGen -> Interest -> (Double, StdGen)
sampleInterest gen (Interest a b) = sampleBeta gen (max 0.05 a) (max 0.05 b)

-- | 从贝塔分布抽样：两个伽马分布的比。
sampleBeta :: StdGen -> Double -> Double -> (Double, StdGen)
sampleBeta gen a b =
  let (x, g1) = sampleGamma gen a
      (y, g2) = sampleGamma g1 b
   in (if x + y <= 0 then 0.5 else x / (x + y), g2)

{- | 伽马分布抽样（Marsaglia 与 Tsang 的方法）；形状参数小于 1 时用 @Gamma(a+1)·U^(1/a)@。
-}
sampleGamma :: StdGen -> Double -> (Double, StdGen)
sampleGamma gen shape
  | shape < 1 =
      let (g, gen1) = sampleGamma gen (shape + 1)
          (u, gen2) = randomR (1e-12, 1) gen1
       in (g * u ** (1 / shape), gen2)
  | otherwise = loop gen
 where
  d = shape - 1 / 3
  c = 1 / sqrt (9 * d)
  loop g =
    let (z, g1) = normal g
        v = (1 + c * z) ** 3
        (u, g2) = randomR (1e-12, 1) g1
     in if v > 0 && log u < 0.5 * z * z + d - d * v + d * log v
          then (d * v, g2)
          else loop g2

-- | 标准正态分布（Box–Muller）。
normal :: StdGen -> (Double, StdGen)
normal gen =
  let (u1, g1) = randomR (1e-12, 1) gen
      (u2, g2) = randomR (0, 1) g1
   in (sqrt (-2 * log u1) * cos (2 * pi * u2), g2)
