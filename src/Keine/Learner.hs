{- | 学习者模型：由课程与反馈记录推导，纯函数，不保存。

__最近发展区的落实。__ 维果茨基把学习者“独立能解决问题的水平”（实际发展水平）与“在成人指导下
或与更有能力的同伴合作时能解决问题的水平”（潜在发展水平）之间的距离称为最近发展区。这里用两个数
（难度刻度 1 到 10）来估计：@actual@ 是独立水平，@potential@ 是借助支架能达到的水平。课程的目标
难度取 @actual + stretch × (potential − actual)@。

__分层估计。__ 一个分支的估计是三层之和：总体 + 部类的偏移 + 分支的偏移。一条反馈带来的修正按
六成、两成半、一成半分给这三层，所以在任何分支上的反馈都会带动所有分支：每天的课落在不同的分支上，
如果只改当前分支，证据就白白散掉了。

__跳级。__ 估计只在证据与它矛盾时移动。连续“太容易”（或连续“太难”）时步子加大：第一次把目标
定在课程难度之上一级，第二次一级半，第三次起两级，移动的比例也随之提高，像验光时先大步换镜片；
一旦出现“正好”或“吃力”就恢复小步细调。只有难度不低于当前估计的课说“太容易”才算数：一节远低于
估计的旧课再说一遍“太容易”，没有新的信息。难度以审稿人估计的为准（见 'lessonDifficulty'）。

__早就知道。__ “早就知道”和“写得太浅”是两回事。前者不该提高难度，而该换冷门的题目：这里另记一个
冷门度（1 到 5），交给选题的智能体。标了“早就知道”的“太容易”只算半份难度证据，也不计入连续次数。

__兴趣。__ 分支、部类、视角、地域、时代与主题标签各有一组贝塔分布的证据计数（喜欢、不喜欢）。
分支的先验取所属部类的均值（强度为 2）。证据按半衰期随时间衰减，兴趣可以转移。证据的来源，由强到弱：
明确的反馈，在候选题目里的取舍（选中的记七成的一份喜欢，看到没选的记四分之一份不喜欢），提问，
以及阅读时长与点开参考资料的次数。

__系列。__ 一课的反馈是“想深入”或“很感兴趣”时，它所在的那一串课成为活跃的系列，调度会优先接着讲，
最长 @seriesMax@ 课；最新一课还没有反馈的系列在等待，不参与调度。

__复习。__ 每课的卡片按莱特纳盒子安排复习：记得就升一盒、间隔加倍；模糊留在原盒；忘了退回第一盒。
卡片的内容在新课里重新出现过（'Seen'）时，下次复习往后推一个间隔，不升盒。
-}
module Keine.Learner (
  -- * 模型
  Learner (..),
  Band (..),
  Interest (..),
  CardState (..),
  Series (..),
  Facets (..),
  buildLearner,

  -- * 查询
  bandFor,
  partBand,
  targetDifficulty,
  leafInterest,
  partInterestOf,
  lensInterestOf,
  regionInterestOf,
  eraInterestOf,
  topicInterests,
  interestMean,
  dueCards,
  masteredCards,
  levelLabel,
  levelDescription,
  obscurityDescription,
  clampLevel,
) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day, UTCTime, addDays, diffDays, utctDay)
import Keine.Config (LearnerConfig (..))
import Keine.Taxonomy (Category (..), parseCategory)
import Keine.Text (hanCount)
import Keine.Types

-- | 一个分支（或部类、总体）上的最近发展区估计。@evidence@ 是累计的证据条数。
data Band = Band
  { actual :: Double
  , potential :: Double
  , evidence :: Int
  }
  deriving stock (Eq, Show)

-- | 相对上一层估计的偏移：独立水平与潜在水平各一个。
data Shift = Shift Double Double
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

-- | 一个活跃的系列：第一课、最新一课、已有几课。
data Series = Series
  { root :: Text
  , latest :: Text
  , size :: Int
  }
  deriving stock (Eq, Show)

-- | 一课（或一个候选题目）在各个维度上的位置，兴趣的证据按它记。
data Facets = Facets
  { category :: Text
  , lens :: Text
  , regions :: [Text]
  , era :: Maybe Text
  , topics :: [Text]
  }

data Learner = Learner
  { settings :: LearnerConfig
  , overall :: Band
  , partShift :: Map.Map Text Shift
  , leafShift :: Map.Map Text Shift
  , partEvidence :: Map.Map Text Int
  , leafEvidence :: Map.Map Text Int
  -- ^ 按“部类/分支”。
  , streak :: Int
  -- ^ 正数：连续几次“太容易”；负数：连续几次“太难”。
  , obscurity :: Double
  -- ^ 冷门度，1 到 5。
  , leafLikes :: Map.Map Text Interest
  , partLikes :: Map.Map Text Interest
  , lensLikes :: Map.Map Text Interest
  , regionLikes :: Map.Map Text Interest
  , eraLikes :: Map.Map Text Interest
  , topicLikes :: Map.Map Text Interest
  , lessonCount :: Map.Map Text Int
  -- ^ 每个分支上过几课。
  , partCount :: Map.Map Text Int
  , lastSeen :: Map.Map Text Day
  , cardStates :: Map.Map Text CardState
  , series :: [Series]
  -- ^ 活跃的系列，最早表示想继续的在前。
  , comments :: [(Day, Text, Text)]
  -- ^ 最近的留言：日期、课的编号、内容，新的在前。
  , activeDays :: Set.Set Day
  , feedbackCount :: Int
  }

--------------------------------------------------------------------------------
-- 推导
--------------------------------------------------------------------------------

-- | 从全部课程与记录推导学习者模型。@today@ 用来计算兴趣证据的衰减。
buildLearner :: LearnerConfig -> Day -> [Lesson] -> [Event] -> Learner
buildLearner settings today lessons events =
  withSeries (applyEngagement (foldl apply withLessons effective))
 where
  byId = Map.fromList [(l.lessonId, l) | l <- lessons]
  sorted = sortOn (.at) events
  start =
    Learner
      { settings
      , overall = Band settings.initialActual settings.initialPotential 0
      , partShift = Map.empty
      , leafShift = Map.empty
      , partEvidence = Map.empty
      , leafEvidence = Map.empty
      , streak = 0
      , obscurity = 2.5
      , leafLikes = Map.empty
      , partLikes = Map.empty
      , lensLikes = Map.empty
      , regionLikes = Map.empty
      , eraLikes = Map.empty
      , topicLikes = Map.empty
      , lessonCount = Map.empty
      , partCount = Map.empty
      , lastSeen = Map.empty
      , cardStates = Map.empty
      , series = []
      , comments = []
      , activeDays = Set.empty
      , feedbackCount = 0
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
          }

  -- 同一课的反馈、同一份菜单里的取舍，都只算最后一次；同一课同一方向的重讲只算第一次。
  lastFeedback = Map.fromList [(f.lesson, e.at) | e@Event{body = EFeedback f} <- sorted]
  lastChoice = Map.fromList [(c.menu, e.at) | e@Event{body = EChose c} <- sorted]
  firstVariant = Map.fromListWith min [((v.lesson, v.direction), e.at) | e@Event{body = EVariant v} <- sorted]
  effective = filter keep sorted
   where
    keep e = case e.body of
      EFeedback f -> Map.lookup f.lesson lastFeedback == Just e.at
      EChose c -> Map.lookup c.menu lastChoice == Just e.at
      EVariant v -> Map.lookup (v.lesson, v.direction) firstVariant == Just e.at
      _ -> True

  -- 兴趣证据的权重：按半衰期衰减。
  weightAt :: UTCTime -> Double
  weightAt at =
    let age = fromIntegral (max 0 (diffDays today (utctDay at))) :: Double
     in 0.5 ** (age / max 1 settings.interestHalfLifeDays)

  apply learner e =
    let day = utctDay e.at
        active = learner{activeDays = Set.insert day learner.activeDays}
        w = weightAt e.at
     in case e.body of
          EFeedback f -> maybe active (feedback active w day f) (Map.lookup f.lesson byId)
          EAsked a -> maybe active (\l -> like (0.5 * w) 0 (facetsOf l) active) (Map.lookup a.lesson byId)
          EReplied _ -> active
          EReview r -> active{cardStates = Map.adjust (review day r.recall) r.card active.cardStates}
          EChose c ->
            let chosen = foldl (\acc p -> like (0.7 * w) 0 (pickFacets p) acc) active c.picked
             in if null c.picked then active else foldl (\acc p -> like 0 (0.25 * w) (pickFacets p) acc) chosen c.passed
          EEngaged _ -> active
          EVariant v -> maybe active (variant active v) (Map.lookup v.lesson byId)

  feedback learner w day f l =
    let d = lessonDifficulty l
        key = l.plan.category
        band = bandFor learner key
        familiar = f.known == Just Known
        -- 只有难度不低于当前估计的课说“太容易”才带来新的信息；“太难”同理。
        informative = case f.felt of
          TooEasy -> d >= band.actual - 0.5
          TooHard -> d <= band.potential + 0.5
          _ -> True
        streak' = case f.felt of
          TooEasy
            | familiar || not informative -> max 0 learner.streak
            | otherwise -> max 0 learner.streak + 1
          TooHard
            | not informative -> min 0 learner.streak
            | otherwise -> min 0 learner.streak - 1
          _ -> 0
        run = fromIntegral (abs streak') :: Double
        extreme = f.felt == TooEasy || f.felt == TooHard
        jumping = extreme && informative && not familiar
        jump = if jumping then min 1.5 (0.5 * run) else 0
        rate
          | familiar && f.felt == TooEasy = settings.rate * 0.5
          | jumping = min 0.9 (settings.rate + 0.15 * (run - 1))
          | otherwise = settings.rate
        observations = case f.felt of
          TooEasy -> [AtLeastActual (d + 0.5 + jump), AtLeastPotential (d + 1.5 + jump)]
          JustRight -> [AtLeastActual (d - 0.5), AtMostActual d, AtLeastPotential (d + 1)]
          Stretch -> [AtMostActual (d - 1), AtLeastPotential d, AtMostPotential (d + 0.5)]
          TooHard -> [AtMostActual (d - 1.5 - jump), AtMostPotential (d - 0.5 - jump)]
        (plus, minus) = case f.liking of
          Love -> (2, 0)
          Fine -> (0.5, 0.5)
          Meh -> (0, 2)
        novelty = case (f.known, f.felt) of
          (Just Known, _) -> 0.6
          (Just Heard, _) -> 0.15
          (Just Fresh, _) -> -0.1
          (Nothing, TooEasy) -> 0.2
          (Nothing, TooHard) -> -0.1
          _ -> 0
        updated = like (w * (plus + if f.wantMore then 1 else 0)) (w * minus) (facetsOf l) (observe rate observations learner l)
     in updated
          { streak = streak'
          , obscurity = max 1 (min 5 (learner.obscurity + novelty))
          , comments = take 30 ([(day, l.lessonId, f.comment) | f.comment /= ""] <> updated.comments)
          , feedbackCount = updated.feedbackCount + 1
          }

  -- 要求讲浅一点：这一节超出了独立水平；要求讲深一点：还有余力。只算小份的证据。
  variant learner v l =
    let d = lessonDifficulty l
        observations = case v.direction of
          Simpler -> [AtMostActual (d - 0.5)]
          Deeper -> [AtLeastActual (d + 0.5), AtLeastPotential (d + 1.5)]
     in observe (settings.rate * 0.3) observations learner l

  -- 按观察算出当前分支的估计该移动多少，再按六成、两成半、一成半分给总体、部类与分支。
  observe rate observations learner l =
    let key = l.plan.category
        part = (parseCategory key).part
        band = bandFor learner key
        (a', p') = foldl (step rate) (band.actual, band.potential) observations
        da = a' - band.actual
        dp = p' - band.potential
        shiftBy share (Shift x y) = Shift (x + share * da) (y + share * dp)
        base = learner.overall
        base' = normalize (Band (base.actual + 0.6 * da) (base.potential + 0.6 * dp) (base.evidence + 1))
     in learner
          { overall = base'
          , partShift = Map.insert part (shiftBy 0.25 (Map.findWithDefault (Shift 0 0) part learner.partShift)) learner.partShift
          , leafShift = Map.insert key (shiftBy 0.15 (Map.findWithDefault (Shift 0 0) key learner.leafShift)) learner.leafShift
          , partEvidence = Map.insertWith (+) part 1 learner.partEvidence
          , leafEvidence = Map.insertWith (+) key 1 learner.leafEvidence
          }

  step r (a, p) = \case
    AtLeastActual t | a < t -> (a + r * (t - a), p)
    AtMostActual t | a > t -> (a - r * (a - t), p)
    AtLeastPotential t | p < t -> (a, p + r * (t - p))
    AtMostPotential t | p > t -> (a, p - r * (p - t))
    _ -> (a, p)

  review day recall card =
    let box' = case recall of
          Recalled -> card.box + 1
          Forgot -> 0
          _ -> card.box
        interval = case recall of
          Hazy -> max 1 (boxInterval card.box `div` 2)
          _ -> boxInterval box'
        counted = if recall == Seen then card.reviews else card.reviews + 1
     in card{box = box', due = addDays interval day, reviews = counted}

  {- 阅读时长与点开参考资料的次数：一课的各次记录先合计。读了预计时长（按每分钟约 480 个汉字）
  的一半以上，算一小份喜欢；打开了却只停留不到一成，算一小份不喜欢；每点开一次参考资料再加一点。
  -}
  applyEngagement learner =
    let totals = Map.fromListWith merge [(g.lesson, (g.seconds, g.sourceClicks, e.at)) | e@Event{body = EEngaged g} <- sorted]
        merge (s1, c1, t1) (s2, c2, t2) = (s1 + s2, c1 + c2, max t1 t2)
        one acc (lid, (seconds, clicks, at)) = case Map.lookup lid byId of
          Nothing -> acc
          Just l ->
            let expected = max 60 (fromIntegral (sum [hanCount s.body | s <- l.sections]) / 8) :: Double
                ratio = fromIntegral seconds / expected
                w = weightAt at
                plus = (if ratio >= 0.5 then 0.4 else 0) + 0.2 * fromIntegral (min 3 clicks)
                minus = if seconds >= 5 && ratio < 0.1 && clicks == 0 then 0.3 else 0
             in like (w * plus) (w * minus) (facetsOf l) acc
     in foldl one learner (Map.toList totals)

  -- 把课按“接续的上一课”连成串；最新一课的反馈是“想深入”或“很感兴趣”、又没到长度上限的，是活跃的系列。
  withSeries learner =
    let next = Map.fromListWith (\_ old -> old) [(previous, l.lessonId) | l <- sortOn (.createdAt) lessons, Just previous <- [l.plan.thread], Map.member previous byId]
        roots = [l | l <- lessons, maybe True (\t -> not (Map.member t byId)) l.plan.thread]
        chain identifier = identifier : maybe [] chain (Map.lookup identifier next)
        latestFeedback = Map.fromList [(f.lesson, (e.at, f)) | e@Event{body = EFeedback f} <- effective]
        active =
          [ (at, Series{root = l.lessonId, latest = lastId, size = length members})
          | l <- roots
          , let members = chain l.lessonId
          , let lastId = last members
          , length members < settings.seriesMax
          , Just (at, f) <- [Map.lookup lastId latestFeedback]
          , f.wantMore || f.liking == Love
          ]
     in learner{series = map snd (sortOn fst active)}

-- | 一课在各维度上的位置。
facetsOf :: Lesson -> Facets
facetsOf l =
  Facets
    { category = l.plan.category
    , lens = l.plan.lens
    , regions = lessonRegions l
    , era = lessonEra l
    , topics = lessonTopics l
    }

pickFacets :: Pick -> Facets
pickFacets p = Facets{category = p.category, lens = p.lens, regions = maybe [] pure p.region, era = p.era, topics = p.topics}

-- | 给各个维度记上喜欢与不喜欢的证据：分支记全份，部类、视角与时代记半份，地域与主题记七成。
like :: Double -> Double -> Facets -> Learner -> Learner
like plus minus facets learner =
  learner
    { leafLikes = add 1 facets.category learner.leafLikes
    , partLikes = add 0.5 (parseCategory facets.category).part learner.partLikes
    , lensLikes = add 0.5 facets.lens learner.lensLikes
    , regionLikes = foldr (add 0.7) learner.regionLikes facets.regions
    , eraLikes = maybe learner.eraLikes (\e -> add 0.5 e learner.eraLikes) facets.era
    , topicLikes = foldr (add 0.7) learner.topicLikes facets.topics
    }
 where
  add share key
    | plus == 0 && minus == 0 = id
    | otherwise = Map.insertWith combine key (Interest (share * plus) (share * minus))
  combine (Interest a b) (Interest c d) = Interest (a + c) (b + d)

-- | 第 @n@ 盒的复习间隔（天）：1、2、4、8……最长 128 天。
boxInterval :: Int -> Integer
boxInterval n = 2 ^ min 7 (max 0 n)

-- | 对最近发展区的一条观察：某个估计至少（或至多）是多少。
data Observation
  = AtLeastActual Double
  | AtMostActual Double
  | AtLeastPotential Double
  | AtMostPotential Double

-- | 两个水平都在 1 到 10 之间，潜在水平比独立水平至少高半级。
normalize :: Band -> Band
normalize band =
  let a = clampLevel band.actual
   in Band{actual = a, potential = clampLevel (max band.potential (a + 0.5)), evidence = band.evidence}

clampLevel :: Double -> Double
clampLevel = max 1 . min 10

--------------------------------------------------------------------------------
-- 查询
--------------------------------------------------------------------------------

-- | 一个分支的估计：总体 + 部类的偏移 + 分支的偏移。
bandFor :: Learner -> Text -> Band
bandFor learner key =
  let part = (parseCategory key).part
      Shift pa pp = Map.findWithDefault (Shift 0 0) part learner.partShift
      Shift la lp = Map.findWithDefault (Shift 0 0) key learner.leafShift
   in normalize
        Band
          { actual = learner.overall.actual + pa + la
          , potential = learner.overall.potential + pp + lp
          , evidence = Map.findWithDefault 0 key learner.leafEvidence
          }

partBand :: Learner -> Text -> Band
partBand learner part =
  let Shift pa pp = Map.findWithDefault (Shift 0 0) part learner.partShift
   in normalize
        Band
          { actual = learner.overall.actual + pa
          , potential = learner.overall.potential + pp
          , evidence = Map.findWithDefault 0 part learner.partEvidence
          }

-- | 目标难度，按 0.5 取整。
targetDifficulty :: Learner -> Band -> Double
targetDifficulty learner band =
  let raw = band.actual + learner.settings.stretch * (band.potential - band.actual)
   in clampLevel (fromIntegral (round (raw * 2) :: Int) / 2)

interestMean :: Interest -> Double
interestMean (Interest a b) = a / (a + b)

-- | 证据加上均匀的先验。
withUniformPrior :: Map.Map Text Interest -> Text -> Interest
withUniformPrior likes key =
  let Interest a b = Map.findWithDefault (Interest 0 0) key likes
   in Interest (1 + a) (1 + b)

partInterestOf :: Learner -> Text -> Interest
partInterestOf learner = withUniformPrior learner.partLikes

lensInterestOf :: Learner -> Text -> Interest
lensInterestOf learner = withUniformPrior learner.lensLikes

regionInterestOf :: Learner -> Text -> Interest
regionInterestOf learner = withUniformPrior learner.regionLikes

eraInterestOf :: Learner -> Text -> Interest
eraInterestOf learner = withUniformPrior learner.eraLikes

-- | 分支的兴趣：证据加上以部类均值为中心、强度为 2 的先验。
leafInterest :: Learner -> Text -> Interest
leafInterest learner key =
  let m = interestMean (partInterestOf learner (parseCategory key).part)
      Interest a b = Map.findWithDefault (Interest 0 0) key learner.leafLikes
   in Interest (2 * m + a) (2 * (1 - m) + b)

-- | 有证据的主题标签及其兴趣均值（带均匀先验），最喜欢的在前。
topicInterests :: Learner -> [(Text, Double)]
topicInterests learner =
  sortOn (Down . snd) [(topic, interestMean (withUniformPrior learner.topicLikes topic)) | topic <- Map.keys learner.topicLikes]

-- | 今天到期的卡片，到期早的在前。
dueCards :: Day -> Learner -> [(Text, CardState)]
dueCards today learner = sortOn (\(_, c) -> (c.due, c.box)) [(k, c) | (k, c) <- Map.toList learner.cardStates, c.due <= today]

-- | 已经升到第 3 盒以上（至少连续记住三次）的卡片。
masteredCards :: Learner -> [(Text, CardState)]
masteredCards learner = [(k, c) | (k, c) <- Map.toList learner.cardStates, c.box >= 3]

-- | 难度刻度的名称。
levelLabel :: Double -> Text
levelLabel d
  | d < 2.5 = "入门"
  | d < 4.5 = "通识"
  | d < 6.5 = "进阶"
  | d < 8.5 = "专业"
  | otherwise = "前沿"

-- | 难度刻度的说明，写进备课与审稿的提示词。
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

-- | 冷门度的说明，写进选题的提示词。
obscurityDescription :: Double -> Text
obscurityDescription x
  | x < 2 = "常见的经典题材也可以选"
  | x < 3 = "避开各领域最出名的那几个题材（科普书和通识课反复讲的名篇）"
  | x < 4 = "只选内行熟悉、一般读者很少听说的题材；通识课和畅销科普里常见的一律不选"
  | otherwise = "他读得很广，常见题材多半早就知道。只选冷门的：专门的研究、地方性的史实、近年的论文或事件，一般读者几乎不会碰到的"
