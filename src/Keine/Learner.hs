{- | 学习者模型：由课程与反馈记录推导，纯函数，不保存。

__最近发展区的落实。__ 维果茨基把学习者“独立能解决问题的水平”（实际发展水平）与“在成人指导下
或与更有能力的同伴合作时能解决问题的水平”（潜在发展水平）之间的距离称为最近发展区。这里在每个
分支上记两个数（难度刻度 1 到 10）：

* @actual@：独立水平。没看提示就答好了题、觉得“太容易”，是它的证据；
* @potential@：借助支架能达到的水平。看了旁批与提示才跟上（“吃力但跟得上”、看过提示后答好），
  是它的证据；“太难”说明超出了它。

课程的目标难度取 @actual + stretch × (potential − actual)@：比独立水平高，又不越过潜在水平。
每条反馈把相应的估计向证据移动一步（只在证据与估计矛盾时移动，例如“太容易”只会抬高，不会压低），
移动幅度为 @rate@；同时以较小的幅度更新所属部类与总体的估计。没有记录的分支借用部类的估计，
部类没有记录时借用总体的估计，所以在一个分支上的进步也会让同部类的陌生分支起点更高。

“正好”意味着学习发生在最近发展区里：独立水平会随之上移，潜在水平也被推高，于是持续的“正好”
会让难度稳步上升，这就是“发展”。

__兴趣。__ 分支、部类与视角各有一组贝塔分布的证据计数（喜欢、不喜欢）。分支的先验取所属部类的
均值（强度为 2），所以对一个分支的好恶会部分地传到同部类的其他分支。证据按半衰期随时间衰减，
兴趣可以转移。课表用汤普森抽样，兴趣越明确越常被抽到，不确定的方向仍有机会。

__复习。__ 每课的卡片按莱特纳盒子安排复习：记得就升一盒、间隔加倍；模糊留在原盒；忘了退回第一盒。
-}
module Keine.Learner (
  -- * 模型
  Learner (..),
  Band (..),
  Interest (..),
  CardState (..),
  buildLearner,

  -- * 查询
  bandFor,
  partBand,
  targetDifficulty,
  leafInterest,
  partInterestOf,
  lensInterestOf,
  interestMean,
  dueCards,
  masteredCards,
  pendingThreads,
  levelLabel,
  levelDescription,
  clampLevel,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day, addDays, diffDays, utctDay)
import Keine.Config (LearnerConfig (..))
import Keine.Taxonomy (Category (..), parseCategory)
import Keine.Types

-- | 一个分支（或部类、总体）上的最近发展区估计。@evidence@ 是累计的证据条数。
data Band = Band
  { actual :: Double
  , potential :: Double
  , evidence :: Int
  }
  deriving stock (Eq, Show)

-- | 兴趣的证据计数（已经按时间衰减）。
data Interest = Interest
  { liked :: Double
  , disliked :: Double
  }
  deriving stock (Eq, Show)

-- | 一张卡片的复习状态：第几盒、哪天到期、复习过几次。
data CardState = CardState
  { box :: Int
  , due :: Day
  , reviews :: Int
  , lesson :: Text
  , index :: Int
  }
  deriving stock (Eq, Show)

data Learner = Learner
  { settings :: LearnerConfig
  , leaves :: Map.Map Text Band
  -- ^ 按“部类/分支”。
  , partBands :: Map.Map Text Band
  , overall :: Band
  , leafLikes :: Map.Map Text Interest
  , partLikes :: Map.Map Text Interest
  , lensLikes :: Map.Map Text Interest
  , lessonCount :: Map.Map Text Int
  -- ^ 每个分支上过几课。
  , partCount :: Map.Map Text Int
  , lastSeen :: Map.Map Text Day
  , cardStates :: Map.Map Text CardState
  , threads :: [Text]
  -- ^ 点了“想深入”、还没有接续的课，旧的在前。
  , comments :: [(Day, Text, Text)]
  -- ^ 最近的留言：日期、课的编号、内容，新的在前。
  , activeDays :: Set.Set Day
  , feedbackCount :: Int
  , answerCount :: Int
  }

--------------------------------------------------------------------------------
-- 推导
--------------------------------------------------------------------------------

-- | 从全部课程与记录推导学习者模型。@today@ 用来计算兴趣证据的衰减。
buildLearner :: LearnerConfig -> Day -> [Lesson] -> [Event] -> Learner
buildLearner settings today lessons events =
  foldl apply withLessons (effective (sortOn (.at) events))
 where
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]
  start =
    Learner
      { settings
      , leaves = Map.empty
      , partBands = Map.empty
      , overall = Band settings.initialActual settings.initialPotential 0
      , leafLikes = Map.empty
      , partLikes = Map.empty
      , lensLikes = Map.empty
      , lessonCount = Map.empty
      , partCount = Map.empty
      , lastSeen = Map.empty
      , cardStates = Map.empty
      , threads = []
      , comments = []
      , activeDays = Set.empty
      , feedbackCount = 0
      , answerCount = 0
      }
  withLessons = foldl addLesson start (sortOn (.createdAt) lessons)
  addLesson learner l =
    let key = l.plan.category
        part = (parseCategory key).part
        newCards = Map.fromList [(cardId l.lessonId k, CardState 0 (addDays 1 l.day) 0 l.lessonId k) | k <- [0 .. length l.cards - 1]]
     in learner
          { lessonCount = Map.insertWith (+) key 1 learner.lessonCount
          , partCount = Map.insertWith (+) part 1 learner.partCount
          , lastSeen = Map.insertWith max key l.day learner.lastSeen
          , cardStates = Map.union learner.cardStates newCards
          , threads = case l.plan.thread of
              Just previous -> filter (/= previous) learner.threads
              Nothing -> learner.threads
          }

  -- 同一课的反馈只算最后一次；同一道题的点评只算最后一次。
  effective evs =
    let lastFeedback = Map.fromList [(f.lesson, e.at) | e@Event{body = EFeedback f} <- evs]
        lastCritique = Map.fromList [((c.lesson, c.question), e.at) | e@Event{body = ECritique c} <- evs]
        keep e = case e.body of
          EFeedback f -> Map.lookup f.lesson lastFeedback == Just e.at
          ECritique c -> Map.lookup (c.lesson, c.question) lastCritique == Just e.at
          _ -> True
     in filter keep evs

  -- 兴趣证据的权重：按半衰期衰减。
  weight :: Event -> Double
  weight e =
    let age = fromIntegral (max 0 (diffDays today (utctDay e.at))) :: Double
     in 0.5 ** (age / max 1 settings.interestHalfLifeDays)

  apply learner e =
    let day = utctDay e.at
        active = learner{activeDays = Set.insert day learner.activeDays}
        w = weight e
     in case e.body of
          EFeedback f -> maybe active (feedback active w day f) (Map.lookup f.lesson byId)
          ECritique c -> maybe active (critique active c) (Map.lookup c.lesson byId)
          EAnswer a -> case Map.lookup a.lesson byId of
            Just l -> (like active l (0.5 * w) 0){answerCount = active.answerCount + 1}
            Nothing -> active
          EAsked a -> maybe active (\l -> like active l (0.5 * w) 0) (Map.lookup a.lesson byId)
          EReplied _ -> active
          EReview r -> active{cardStates = Map.adjust (review day r.recall) r.card active.cardStates}

  feedback learner w day f l =
    let d = l.plan.difficulty
        observations = case f.felt of
          TooEasy -> [AtLeastActual (d + 0.5), AtLeastPotential (d + 1.5)]
          JustRight -> [AtLeastActual (d - 0.5), AtLeastPotential (d + 1)]
          Stretch -> [AtMostActual (d - 1), AtLeastPotential d]
          TooHard -> [AtMostActual (d - 1.5), AtMostPotential (d - 0.5)]
        (plus, minus) = case f.liking of
          Love -> (2, 0)
          Fine -> (0.5, 0.5)
          Meh -> (0, 2)
        liked' = like (observe 1 observations learner l) l (w * (plus + if f.wantMore then 1 else 0)) (w * minus)
        threads'
          | f.wantMore = filter (/= l.lessonId) liked'.threads <> [l.lessonId | not (continued l.lessonId)]
          | otherwise = filter (/= l.lessonId) liked'.threads
     in liked'
          { threads = threads'
          , comments = take 30 ([(day, l.lessonId, f.comment) | f.comment /= ""] <> liked'.comments)
          , feedbackCount = liked'.feedbackCount + 1
          }

  continued previous = any (\l -> l.plan.thread == Just previous) lessons

  -- 第 1 题（理解）比课程难度低半级，第 3 题（迁移）高半级。
  critique learner c l =
    let dq = l.plan.difficulty + 0.5 * fromIntegral (c.question - 2)
        good = c.score >= 2
        observations = case (good, c.hints > 0) of
          (True, False) -> [AtLeastActual dq]
          (True, True) -> [AtLeastPotential (dq + 0.5)]
          (False, True) -> [AtMostPotential dq]
          (False, False) -> [AtMostActual (dq - 0.5)]
     in observe 0.5 observations learner l

  -- 按观察更新分支、部类与总体；分支、部类第一次有证据时从上一层的估计出发。
  observe scale observations learner l =
    let key = l.plan.category
        part = (parseCategory key).part
        r = learner.settings.rate * scale
        overall' = update (r * 0.25) observations learner.overall
        partStart = Map.findWithDefault learner.overall part learner.partBands
        partBand' = update (r * 0.5) observations partStart
        leafStart = Map.findWithDefault partStart key learner.leaves
        leafBand' = update r observations leafStart
     in learner
          { overall = overall'
          , partBands = Map.insert part partBand' learner.partBands
          , leaves = Map.insert key leafBand' learner.leaves
          }

  like learner l plus minus =
    let key = l.plan.category
        part = (parseCategory key).part
        add k x y = Map.insertWith combine k (Interest x y)
        combine (Interest a b) (Interest c d) = Interest (a + c) (b + d)
     in learner
          { leafLikes = add key plus minus learner.leafLikes
          , partLikes = add part (plus / 2) (minus / 2) learner.partLikes
          , lensLikes = add l.plan.lens (plus / 2) (minus / 2) learner.lensLikes
          }

  review day recall card =
    let box' = case recall of
          Recalled -> card.box + 1
          Hazy -> card.box
          Forgot -> 0
        interval = case recall of
          Hazy -> max 1 (boxInterval card.box `div` 2)
          _ -> boxInterval box'
     in card{box = box', due = addDays interval day, reviews = card.reviews + 1}

-- | 第 @n@ 盒的复习间隔（天）：1、2、4、8……最长 128 天。
boxInterval :: Int -> Integer
boxInterval n = 2 ^ min 7 (max 0 n)

-- | 对最近发展区的一条观察：某个估计至少（或至多）是多少。
data Observation
  = AtLeastActual Double
  | AtMostActual Double
  | AtLeastPotential Double
  | AtMostPotential Double

{- | 把估计向观察移动 @r@ 的比例；只在两者矛盾时移动。之后保证潜在水平比独立水平至少高半级，
两者都在 1 到 10 之间。
-}
update :: Double -> [Observation] -> Band -> Band
update r observations band =
  let moved = foldl step band observations
      a = clampLevel moved.actual
      p = clampLevel (max moved.potential (a + 0.5))
   in Band{actual = a, potential = p, evidence = band.evidence + 1}
 where
  step (Band a p e) = \case
    AtLeastActual t | a < t -> Band (a + r * (t - a)) p e
    AtMostActual t | a > t -> Band (a - r * (a - t)) p e
    AtLeastPotential t | p < t -> Band a (p + r * (t - p)) e
    AtMostPotential t | p > t -> Band a (p - r * (p - t)) e
    _ -> Band a p e

clampLevel :: Double -> Double
clampLevel = max 1 . min 10

--------------------------------------------------------------------------------
-- 查询
--------------------------------------------------------------------------------

-- | 一个分支的估计：分支没有记录时用部类的，部类也没有时用总体的。
bandFor :: Learner -> Text -> Band
bandFor learner key =
  case Map.lookup key learner.leaves of
    Just band -> band
    Nothing -> partBand learner (parseCategory key).part

partBand :: Learner -> Text -> Band
partBand learner part = Map.findWithDefault learner.overall part learner.partBands

-- | 目标难度，按 0.5 取整。
targetDifficulty :: Learner -> Band -> Double
targetDifficulty learner band =
  let raw = band.actual + learner.settings.stretch * (band.potential - band.actual)
   in clampLevel (fromIntegral (round (raw * 2) :: Int) / 2)

interestMean :: Interest -> Double
interestMean (Interest a b) = a / (a + b)

-- | 部类的兴趣：证据加上均匀的先验。
partInterestOf :: Learner -> Text -> Interest
partInterestOf learner part =
  let Interest a b = Map.findWithDefault (Interest 0 0) part learner.partLikes
   in Interest (1 + a) (1 + b)

-- | 分支的兴趣：证据加上以部类均值为中心、强度为 2 的先验。
leafInterest :: Learner -> Text -> Interest
leafInterest learner key =
  let m = interestMean (partInterestOf learner (parseCategory key).part)
      Interest a b = Map.findWithDefault (Interest 0 0) key learner.leafLikes
   in Interest (2 * m + a) (2 * (1 - m) + b)

lensInterestOf :: Learner -> Text -> Interest
lensInterestOf learner lens =
  let Interest a b = Map.findWithDefault (Interest 0 0) lens learner.lensLikes
   in Interest (1 + a) (1 + b)

-- | 今天到期的卡片，到期早的在前。
dueCards :: Day -> Learner -> [(Text, CardState)]
dueCards today learner = sortOn (\(_, c) -> (c.due, c.box)) [(k, c) | (k, c) <- Map.toList learner.cardStates, c.due <= today]

-- | 已经升到第 3 盒以上（至少连续记住三次）的卡片。
masteredCards :: Learner -> [(Text, CardState)]
masteredCards learner = [(k, c) | (k, c) <- Map.toList learner.cardStates, c.box >= 3]

pendingThreads :: Learner -> [Text]
pendingThreads = (.threads)

-- | 难度刻度的名称。
levelLabel :: Double -> Text
levelLabel d
  | d < 2.5 = "入门"
  | d < 4.5 = "通识"
  | d < 6.5 = "进阶"
  | d < 8.5 = "专业"
  | otherwise = "前沿"

-- | 难度刻度的说明，写进备课的提示词。
levelDescription :: Double -> Text
levelDescription d = fromMaybe "" (lookup (max 1 (min 10 (round d :: Int))) table)
 where
  table =
    [ (1, "入门：中学生能读懂，只需要日常常识，每个术语都要解释")
    , (2, "入门偏上：用生活化的类比引入少量术语，因果链不超过两步")
    , (3, "通识：受过高等教育的普通读者能读懂，像一篇好的科普或历史随笔")
    , (4, "通识偏上：引入该领域的基本框架与核心术语，开始出现数据与史料")
    , (5, "进阶：相当于本科专业课的入门，要求读者跟随多步推理，比较不同解释")
    , (6, "进阶偏上：涉及该领域的经典论争、关键文献或定量分析的思路")
    , (7, "专业：相当于本科高年级或研究生的讨论课，默认读者掌握基本框架")
    , (8, "专业偏上：讨论方法论的局限、反例与学界的分歧所在")
    , (9, "前沿：接近研究前沿，介绍近年的重要研究与尚未解决的问题")
    , (10, "前沿：像给同行写的综述，直接进入争论的细节与证据")
    ]
