-- | 学习者模型、调度与排课、复习排期与记录格式的测试。都是纯函数，不访问网络与模型。
module Main (main) where

import Data.Aeson (decode, eitherDecode, encode)
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), addDays, fromGregorian)
import Keine.Config (LearnerConfig (..), SchedulerConfig (..))
import Keine.Curate qualified as C
import Keine.Learner
import Keine.Planner (planMenu)
import Keine.Scheduler (niceOf)
import Keine.Taxonomy
import Keine.Types
import Keine.View (richText)
import System.Random (mkStdGen)
import Test.Tasty
import Test.Tasty.HUnit

testSettings :: LearnerConfig
testSettings = LearnerConfig{initialActual = 3.5, initialPotential = 5, stretch = 0.6, rate = 0.4, interestHalfLifeDays = 30, seriesMax = 5}

scheduling :: SchedulerConfig
scheduling = SchedulerConfig{lessonTicks = 40, partShare = 0.25, boostDays = 60, seriesNiceBonus = 6}

-- | 六个部类、三十个分支；后三个部类使用地域与时代。
taxonomy :: Taxonomy
taxonomy =
  Taxonomy
    { parts = [Part (partName k) "" [T.pack ("分支" <> show j) | j <- [1 .. 5 :: Int]] (Just (k > 3)) | k <- [1 .. 6 :: Int]]
    , lenses = [Facet "史实考据" "" Nothing, Facet "机制原理" "" Nothing, Facet "时事解读" "" (Just "当代")]
    , regions = [Facet r "" Nothing | r <- ["中国", "日本", "越南", "法国", "德语区"]]
    , eras = [Facet e "" Nothing | e <- ["上古", "中古", "二十世纪", "当代"]]
    , scope = Just (Map.fromList [("部类6/分支1", ["越南"])])
    , periods = Just (Map.fromList [("部类6/分支2", ["上古"])])
    }
 where
  partName k = T.pack ("部类" <> show k)

day0 :: Day
day0 = fromGregorian 2026 12 1

moment :: Day -> Integer -> UTCTime
moment d seconds = UTCTime d (fromInteger seconds)

plain :: Text -> Double -> Plan
plain key difficulty =
  Plan
    { slot = Extend
    , category = key
    , lens = "史实考据"
    , difficulty
    , actual = 3.5
    , potential = 5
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

-- | 一课：只填排课与模型需要的字段。
fromPlan :: Text -> Day -> Integer -> Plan -> Lesson
fromPlan identifier d order plan =
  Lesson
    { lessonId = identifier
    , day = d
    , createdAt = moment d order
    , plan
    , title = "课" <> identifier
    , subtitle = ""
    , hook = ""
    , anchor = ""
    , warmup = Warmup "" ""
    , sections = [Section "一节" (T.replicate 480 "字") ""]
    , concepts = []
    , summary = ""
    , next = []
    , cards = [Card "问一" "答一", Card "问二" "答二"]
    , sources = []
    , model = ""
    , inputTokens = 0
    , outputTokens = 0
    , tags = Nothing
    , review = Nothing
    , recalled = Nothing
    }

mkLesson :: Text -> Day -> Text -> Double -> Lesson
mkLesson identifier d key difficulty = fromPlan identifier d 0 (plain key difficulty)

feedbackOn :: Day -> Text -> Felt -> Liking -> Bool -> Maybe Novelty -> Event
feedbackOn d identifier felt liking wantMore known = Event (moment d 100) (EFeedback (Feedback identifier felt liking wantMore "" known))

fb :: Day -> Text -> Felt -> Liking -> Bool -> Event
fb d identifier felt liking wantMore = feedbackOn d identifier felt liking wantMore Nothing

main :: IO ()
main = defaultMain (testGroup "keine" [learnerTests, schedulerTests, reviewTests, formatTests])

learnerTests :: TestTree
learnerTests =
  testGroup
    "学习者模型"
    [ testCase "没有记录时用初始估计" do
        let learner = buildLearner testSettings day0 [] []
            band = bandFor learner "部类5/分支1"
        (band.actual, band.potential) @?= (3.5, 5)
        targetDifficulty learner band @?= 4.5
    , testCase "太容易抬高两个水平，太难压低两个水平" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            easy = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" TooEasy Fine False]) "部类5/分支1"
            hard = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" TooHard Fine False]) "部类5/分支1"
        assertBool "太容易：独立水平上升" (easy.actual > 3.5)
        assertBool "太容易：潜在水平上升" (easy.potential > 5)
        assertBool "太难：独立水平下降" (hard.actual < 3.5)
        assertBool "太难：潜在水平下降" (hard.potential < 5)
    , testCase "与估计一致的证据不移动估计" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            band = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" Stretch Fine False]) "部类5/分支1"
        (band.actual, band.potential) @?= (3.5, 5)
    , testCase "持续的“正好”让难度稳步上升" do
        let targets = steady JustRight 12
        assertBool ("难度不应下降：" <> show targets) (and (zipWith (<=) targets (drop 1 targets)))
        assertBool ("难度应当上升：" <> show targets) (last targets >= head' targets + 1)
    , testCase "连续的“太容易”跳级：四课之内难度至少升三级" do
        let targets = steady TooEasy 5
        assertBool ("难度：" <> show targets) (targets !! 4 >= head' targets + 3)
    , testCase "跳过头之后，连续的“太难”把难度拉回来" do
        let l1 = mkLesson "a" day0 "部类5/分支1" 8
            l2 = mkLesson "b" (addDays 1 day0) "部类4/分支2" 8
            before = buildLearner testSettings day0 [] []
            unmoved = buildLearner testSettings (addDays 1 day0) [l1, l2] [fb day0 "a" TooHard Fine False, fb (addDays 1 day0) "b" TooHard Fine False]
        unmoved.streak @?= 0
        assertBool "初始估计低于课程难度时，“太难”与估计一致，不移动" (unmoved.overall.actual == before.overall.actual)
        let l3 = mkLesson "c" day0 "部类5/分支1" 4
            l4 = mkLesson "d" (addDays 1 day0) "部类4/分支2" 4
            pulled = buildLearner testSettings (addDays 1 day0) [l3, l4] [fb day0 "c" TooHard Fine False, fb (addDays 1 day0) "d" TooHard Fine False]
        pulled.streak @?= -2
        assertBool "独立水平下降" (pulled.overall.actual < 3)
    , testCase "远低于估计的旧课再说“太容易”，不带来新的信息" do
        let lessons = [mkLesson (T.pack (show k)) (addDays k day0) "部类5/分支1" 4.5 | k <- [0 .. 3]]
            events = [fb (addDays k day0) (T.pack (show k)) TooEasy Fine False | k <- [0 .. 3]]
            two = buildLearner testSettings (addDays 5 day0) (take 2 lessons) (take 2 events)
            four = buildLearner testSettings (addDays 5 day0) lessons events
            here learner = (bandFor learner "部类5/分支1").actual
        assertBool "两次之后这个分支的估计已经高出课程难度" (here two > 5)
        four.streak @?= two.streak
        assertBool "后两次不再上调" (here four - here two < 0.1)
    , testCase "一个分支上的反馈带动所有分支，同部类的多一些" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            learner = buildLearner testSettings day0 [l] [fb day0 "a" TooEasy Fine False]
            own = (bandFor learner "部类5/分支1").actual - 3.5
            sibling = (bandFor learner "部类5/分支2").actual - 3.5
            other = (bandFor learner "部类1/分支1").actual - 3.5
        assertBool (show (own, sibling, other)) (own > sibling && sibling > other && other >= 0.5 * own)
    , testCase "“早就知道”的太容易只算半份难度证据，但提高冷门度" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            plainEasy = buildLearner testSettings day0 [l] [fb day0 "a" TooEasy Fine False]
            knownEasy = buildLearner testSettings day0 [l] [feedbackOn day0 "a" TooEasy Fine False (Just Known)]
            fresh = buildLearner testSettings day0 [l] [feedbackOn day0 "a" JustRight Fine False (Just Fresh)]
        assertBool "难度上调得少" (knownEasy.overall.actual < plainEasy.overall.actual)
        knownEasy.streak @?= 0
        assertBool "冷门度上升" (knownEasy.obscurity > plainEasy.obscurity)
        assertBool "第一次听说时冷门度下降" (fresh.obscurity < 2.5)
    , testCase "审过稿的课按审稿人估计的难度解读反馈" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            reviewed = l{review = Just (Verdict 6.5 [] "" 1)}
            asPlanned = buildLearner testSettings day0 [l] [fb day0 "a" JustRight Fine False]
            asMeasured = buildLearner testSettings day0 [reviewed] [fb day0 "a" JustRight Fine False]
        assertBool "实际更难的课读着正好，说明水平更高" (asMeasured.overall.actual > asPlanned.overall.actual)
    , testCase "要求讲浅一点压低独立水平，讲深一点抬高；同一方向只算一次" do
        let l = mkLesson "a" day0 "部类5/分支1" 3.5
            asked k direction = Event (moment day0 k) (EVariant (Variant "a" 1 direction "" "" ""))
            simpler = buildLearner testSettings day0 [l] [asked 1 Simpler]
            twice = buildLearner testSettings day0 [l] [asked 1 Simpler, asked 2 Simpler]
            deeper = buildLearner testSettings day0 [l] [asked 1 Deeper]
        assertBool "讲浅" (simpler.overall.actual < 3.5)
        twice.overall.actual @?= simpler.overall.actual
        assertBool "讲深" (deeper.overall.actual > 3.5)
    , testCase "同一课的反馈只算最后一次" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            events = [fb day0 "a" TooHard Meh False, Event (moment day0 500) (EFeedback (Feedback "a" TooEasy Love False "" Nothing))]
            learner = buildLearner testSettings day0 [l] events
        assertBool "按最后一次：太容易" ((bandFor learner "部类5/分支1").actual > 3.5)
        assertBool "按最后一次：很感兴趣" (interestMean (leafInterest learner "部类5/分支1") > 0.5)
    , testCase "兴趣证据随时间衰减" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            events = [fb day0 "a" JustRight Love False]
            fresh = interestMean (leafInterest (buildLearner testSettings day0 [l] events) "部类5/分支1")
            old = interestMean (leafInterest (buildLearner testSettings (addDays 90 day0) [l] events) "部类5/分支1")
        assertBool "很感兴趣" (fresh > 0.7)
        assertBool "九十天后减弱" (old < fresh && old > 0.5)
    , testCase "兴趣按标签里的地域、时代与主题记，不按计划里的" do
        let l = (mkLesson "a" day0 "部类5/分支1" 4.5){tags = Just (Tags ["越南"] (Just "二十世纪") ["土地改革"])}
            learner = buildLearner testSettings day0 [l] [fb day0 "a" JustRight Love False]
        assertBool "地域" (interestMean (regionInterestOf learner "越南") > 0.6)
        assertBool "时代" (interestMean (eraInterestOf learner "二十世纪") > 0.55)
        map fst (topicInterests learner) @?= ["土地改革"]
        interestMean (regionInterestOf learner "法国") @?= 0.5
    , testCase "在候选里的取舍：选中的加分，看到没选的略减分；同一份菜单只算最后一次" do
        let pick region = Pick "题" "部类5/分支1" "史实考据" (Just region) Nothing []
            choice k picked passed = Event (moment day0 k) (EChose (Chose "m1" (map pick picked) (map pick passed)))
            learner = buildLearner testSettings day0 [] [choice 1 ["法国"] ["越南"], choice 2 ["越南"] ["法国", "日本"]]
        assertBool "选中的" (interestMean (regionInterestOf learner "越南") > 0.55)
        assertBool "没选的" (interestMean (regionInterestOf learner "法国") < 0.5)
        assertBool "没选的只是略减" (interestMean (regionInterestOf learner "日本") > 0.4)
    , testCase "读得久算一点喜欢，点开就走算一点不喜欢" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            read' seconds = Event (moment day0 900) (EEngaged (Engaged "a" seconds 0))
            long = buildLearner testSettings day0 [l] [read' 30, read' 30]
            glance = buildLearner testSettings day0 [l] [read' 5]
        assertBool "合计读了一分钟（预计时长的全部）" (interestMean (leafInterest long "部类5/分支1") > 0.5)
        assertBool "只停留五秒" (interestMean (leafInterest glance "部类5/分支1") < 0.5)
    , testCase "想深入或很感兴趣的课成为系列，接续之后以最新一课为准，到上限为止" do
        let l1 = mkLesson "a" day0 "部类5/分支1" 4.5
            wanted = [fb day0 "a" JustRight Fine True]
        map (.latest) (buildLearner testSettings day0 [l1] wanted).series @?= ["a"]
        map (.latest) (buildLearner testSettings day0 [l1] [fb day0 "a" JustRight Love False]).series @?= ["a"]
        (buildLearner testSettings day0 [l1] [fb day0 "a" JustRight Fine False]).series @?= []
        let continued k previous = fromPlan (T.pack ("s" <> show k)) (addDays (fromIntegral k) day0) 0 (plain "部类5/分支1" 5){thread = Just previous}
            l2 = continued (2 :: Int) "a"
        -- 第二课还没有反馈：系列在等待。
        (buildLearner testSettings day0 [l1, l2] wanted).series @?= []
        let both = wanted <> [fb (addDays 2 day0) "s2" JustRight Love False]
        [(s.root, s.latest, s.size) | s <- (buildLearner testSettings day0 [l1, l2] both).series] @?= [("a", "s2", 2)]
        -- 排满五课，系列结束。
        let chain = scanl (\previous k -> continued k previous.lessonId) l1 [2 .. 5 :: Int]
            allWanted = [fb (addDays 9 day0) l.lessonId JustRight Love True | l <- chain]
        (buildLearner testSettings (addDays 9 day0) chain allWanted).series @?= []
    ]
 where
  head' = \case
    x : _ -> x
    [] -> 0
  -- 每天在不同的分支上一课，难度取当时的目标难度，反馈总是同一种；返回各天的目标难度。
  steady felt days = go (0 :: Integer) ([], [])
   where
    go k (ls, es)
      | k >= days = []
      | otherwise =
          let d = addDays k day0
              key = T.pack ("部类" <> show (1 + k `mod` 6) <> "/分支" <> show (1 + k `mod` 5))
              learner = buildLearner testSettings d ls es
              target = targetDifficulty learner (bandFor learner key)
              identifier = T.pack (show k)
           in target : go (k + 1) (ls <> [mkLesson identifier d key target], es <> [fb d identifier felt Fine False])

-- | 模拟若干天：每天按调度排三课，学习者按 @react@ 给反馈。返回全部的课。
simulate :: Integer -> (Lesson -> Maybe (Felt, Liking, Bool)) -> [Lesson]
simulate days react = go 0 [] []
 where
  go k lessons events
    | k >= days = lessons
    | otherwise =
        let d = addDays k day0
            learner = buildLearner testSettings d lessons events
            plans = planMenu (mkStdGen (fromIntegral k * 7 + 1)) scheduling taxonomy learner lessons d 3 3
            new = [fromPlan (T.pack (show k <> "-" <> show i)) d i p | (i, p) <- zip [1 ..] plans]
            reactions = [feedbackOn d l.lessonId felt liking more Nothing | l <- new, Just (felt, liking, more) <- [react l]]
         in go (k + 1) (lessons <> new) (events <> reactions)

countsOf :: [Lesson] -> Map.Map Text Int
countsOf lessons = Map.fromListWith (+) [(l.plan.category, 1) | l <- lessons]

schedulerTests :: TestTree
schedulerTests =
  testGroup
    "调度与排课"
    [ testCase "兴趣换算成 nice：中性为 0，喜欢为负，证据少时向中性收缩" do
        niceOf (Interest 1 1) @?= 0
        assertBool "喜欢" (niceOf (Interest 5 1) < niceOf (Interest 2 1) && niceOf (Interest 2 1) < 0)
        assertBool "不喜欢" (niceOf (Interest 1 5) > 0)
        assertBool "范围" (niceOf (Interest 1000 0) >= -20 && niceOf (Interest 0 1000) <= 20)
    , testCase "冷启动：三课在三个不同的分支，难度在区间内" do
        let learner = buildLearner testSettings day0 [] []
            plans = planMenu (mkStdGen 7) scheduling taxonomy learner [] day0 3 3
        length plans @?= 3
        length (nub [p.category | p <- plans]) @?= 3
        assertBool "难度在独立水平与潜在水平之间" (all (\p -> p.difficulty >= p.actual && p.difficulty <= p.potential) plans)
        assertBool "都带着调度的优先级与冷门度" (all (\p -> isJust p.priority && isJust p.obscurity) plans)
    , testCase "只有标了 situated 的部类配地域与时代；分支限定的范围被遵守" do
        let learner = buildLearner testSettings day0 [] []
            plans = concat [planMenu (mkStdGen seed) scheduling taxonomy learner [] day0 3 30 | seed <- [1 .. 5]]
            situatedPart p = (parseCategory p.category).part `elem` ["部类4", "部类5", "部类6"]
        assertBool "不用地域的部类没有地域" (all (\p -> situatedPart p || p.region == Nothing) plans)
        assertBool "用地域的部类都有地域" (all (\p -> not (situatedPart p) || isJust p.region) plans)
        assertBool "限定地域的分支" (and [p.region == Just "越南" | p <- plans, p.category == "部类6/分支1"])
        assertBool "限定时代的分支，即使视角自带时代" (and [p.era == Just "上古" | p <- plans, p.category == "部类6/分支2"])
        assertBool "视角自带的时代" (and [p.era == Just "当代" | p <- plans, p.lens == "时事解读", p.category /= "部类6/分支2"])
    , testCase "老化：没有偏好时，三十个分支在二十天里都轮到，各分支的课数相差不大" do
        let counts = countsOf (simulate 20 (const (Just (JustRight, Fine, False))))
        Map.size counts @?= 30
        assertBool ("课数：" <> show (Map.elems counts)) (maximum (Map.elems counts) <= 3)
    , testCase "喜欢的方向上得更勤，但不独占" do
        let loved = "部类2/分支3"
            react l = Just (JustRight, if l.plan.category == loved then Love else Fine, False)
            lessons = simulate 120 react
            counts = countsOf lessons
            mine = Map.findWithDefault 0 loved counts
            others = [c | (k, c) <- Map.toList counts, k /= loved]
            average = fromIntegral (sum others) / fromIntegral (length others) :: Double
        assertBool ("喜欢的 " <> show mine <> " 课，其余平均 " <> show average) (fromIntegral mine >= 2.5 * average)
        assertBool "不超过全部课时的三分之一" (mine * 3 <= length lessons)
        assertBool "其余分支都还轮得到" (length others == 29 && minimum others >= 3)
    , testCase "喜欢的方向多了，它们合计的课时会饱和，探索不被挤掉" do
        let loved = ["部类1/分支1", "部类2/分支2", "部类3/分支3", "部类4/分支4", "部类5/分支5", "部类6/分支3"]
            react l = Just (JustRight, if l.plan.category `elem` loved then Love else Fine, False)
            lessons = simulate 120 react
            mine = length [() | l <- lessons, l.plan.category `elem` loved]
            counts = countsOf lessons
        assertBool ("喜欢的合计 " <> show mine <> " / " <> show (length lessons)) (mine * 10 >= length lessons * 3 && mine * 10 <= length lessons * 7)
        assertBool "二十四个中性的分支都轮得到" (Map.size counts == 30)
    , testCase "不喜欢的方向上得少，但不会饿死" do
        let disliked = "部类3/分支2"
            react l = Just (JustRight, if l.plan.category == disliked then Meh else Fine, False)
            counts = countsOf (simulate 150 react)
            mine = Map.findWithDefault 0 disliked counts
            others = [c | (k, c) <- Map.toList counts, k /= disliked]
            average = fromIntegral (sum others) / fromIntegral (length others) :: Double
        assertBool ("不喜欢的 " <> show mine <> " 课，其余平均 " <> show average) (mine >= 2 && fromIntegral mine <= 0.6 * average)
    , testCase "系列：想继续的课第二天排在最前，接着上一课；一天里至少留一课给别的方向" do
        let l1 = mkLesson "a" day0 "部类5/分支1" 4.5
            l2 = mkLesson "b" day0 "部类4/分支2" 4.5
            events = [fb day0 "a" JustRight Love True, fb day0 "b" JustRight Love True]
            tomorrow = addDays 1 day0
            learner = buildLearner testSettings tomorrow [l1, l2] events
            plans = planMenu (mkStdGen 1) scheduling taxonomy learner [l1, l2] tomorrow 2 4
        case plans of
            first : second : rest -> do
              first.slot @?= Deepen
              assertBool "接着其中一课" (first.thread `elem` [Just "a", Just "b"])
              first.seriesIndex @?= Just 2
              assertBool "难度至少高半级" (first.difficulty >= 5)
              assertBool "一天两课时只排一课系列" (second.thread == Nothing)
              assertBool "另一个系列排在后面的候选里" (any (\p -> isJust p.thread && p.thread /= first.thread) rest)
            _ -> assertFailure "没有排出课"
    , testCase "系列里的课每天接着排，直到学习者不再表示想继续" do
        let react l
              | l.plan.category == "部类2/分支3" = Just (JustRight, Love, True)
              | otherwise = Just (JustRight, Fine, False)
            lessons = simulate 12 react
            chained = [l | l <- lessons, isJust l.plan.thread]
        assertBool ("系列课 " <> show (length chained)) (length chained >= 3)
        assertBool "系列序号不超过上限" (all (\l -> maybe True (<= 5) l.plan.seriesIndex) chained)
    ]

reviewTests :: TestTree
reviewTests =
  testGroup
    "复习"
    [ testCase "新卡片第二天到期；记得升盒、间隔加倍；忘了回到第一盒" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            card = cardId "a" 0
            next = addDays 1 day0
            review recall d = Event (moment d 50) (EReview (Review card recall))
            learnerAfter events today = buildLearner testSettings today [l] events
        map fst (dueCards next (learnerAfter [] next)) @?= [cardId "a" 0, cardId "a" 1]
        let afterRecall = learnerAfter [review Recalled next] next
        fmap (.due) (Map.lookup card afterRecall.cardStates) @?= Just (addDays 2 next)
        fmap (.box) (Map.lookup card afterRecall.cardStates) @?= Just 1
        let afterForget = learnerAfter [review Recalled next, review Forgot (addDays 2 next)] next
        fmap (.box) (Map.lookup card afterForget.cardStates) @?= Just 0
    , testCase "内容在新课里重新出现：下次复习往后推，不升盒，也不算复习次数" do
        let l = mkLesson "a" day0 "部类5/分支1" 4.5
            card = cardId "a" 0
            seen = Event (moment (addDays 3 day0) 50) (EReview (Review card Seen))
            learner = buildLearner testSettings (addDays 3 day0) [l] [seen]
        fmap (\c -> (c.box, c.due, c.reviews)) (Map.lookup card learner.cardStates) @?= Just (0, addDays 4 day0, 0)
    ]

formatTests :: TestTree
formatTests =
  testGroup
    "格式"
    [ testCase "记录写成 JSON 再读回来不变" do
        let events =
              [ feedbackOn day0 "a" Stretch Love True (Just Heard)
              , Event (moment day0 1) (EAsked (Asked "a" "问题"))
              , Event (moment day0 2) (EReview (Review "a#0" Seen))
              , Event (moment day0 3) (EChose (Chose "m" [Pick "题" "部类5/分支1" "史实考据" (Just "越南") Nothing ["税制"]] []))
              , Event (moment day0 4) (EEngaged (Engaged "a" 300 2))
              , Event (moment day0 5) (EVariant (Variant "a" 2 Deeper "正文" "旁批" "模型"))
              ]
        fmap (map encode) (traverse (decode . encode) events :: Maybe [Event]) @?= Just (map encode events)
    , testCase "旧的记录与课程（没有后来加的字段）照常读入" do
        let oldFeedback = "{\"at\":\"2026-12-12T17:14:21Z\",\"comment\":\"\",\"felt\":\"TooEasy\",\"kind\":\"feedback\",\"lesson\":\"x\",\"liking\":\"Fine\",\"want_more\":false}"
        case eitherDecode (BLC.pack oldFeedback) :: Either String Event of
          Right Event{body = EFeedback f} -> f.known @?= Nothing
          other -> assertFailure ("读不出旧的反馈：" <> show (fmap (const ()) other))
        let old = mkLesson "a" day0 "部类5/分支1" 4.5
            written = BLC.unpack (encode old)
        -- 空着的新字段不写出来，所以这份 JSON 就是旧课的样子。
        assertBool "没有写出空的新字段" (not (any (`T.isInfixOf` T.pack written) ["\"tags\"", "\"review\"", "\"region\""]))
        case eitherDecode (BLC.pack written) :: Either String Lesson of
          Right l -> do
            lessonRegions l @?= []
            lessonDifficulty l @?= 4.5
          Left problem -> assertFailure problem
    , testCase "修改交过的稿子：只换给出的片段，找不到的片段报告出来" do
        let draft =
              C.Draft
                { C.title = "题"
                , C.subtitle = ""
                , C.hook = "同一具骨架，两套说法。"
                , C.anchor = ""
                , C.warmup = Warmup "问" "揭晓：同一具骨架。"
                , C.sections = [Section "一" "正文说同一具骨架。" "旁批"]
                , C.concepts = [Concept "术语" "解释"]
                , C.summary = "总结"
                , C.next = []
                , C.cards = [Card "问" "答"]
                , C.sources = []
                , C.tags = Tags [] Nothing []
                , C.recalled = Nothing
                }
            (amended, missing) = C.applyEdits [C.Edit "同一具骨架" "同一处遗址的两个个体", C.Edit "不存在的片段" "x"] draft
        amended.hook @?= "同一处遗址的两个个体，两套说法。"
        map (.body) amended.sections @?= ["正文说同一处遗址的两个个体。"]
        amended.warmup.reveal @?= "揭晓：同一处遗址的两个个体。"
        amended.title @?= "题"
        missing @?= ["不存在的片段"]
    , testCase "问答按先后配对" do
        let events =
              [ Event (moment day0 1) (EAsked (Asked "a" "问一"))
              , Event (moment day0 2) (EAsked (Asked "a" "问二"))
              , Event (moment day0 3) (EReplied (Replied "a" "答一" ""))
              , Event (moment day0 4) (EAsked (Asked "b" "别的课"))
              ]
        dialogueOf events "a" @?= [("问一", Just "答一"), ("问二", Nothing)]
    , testCase "正文转义 HTML；** 转成加粗；以 > 开头的行是引文" do
        richText "<script>x</script> 与 **要点**\n\n第二段" @?= "<p>&lt;script&gt;x&lt;/script&gt; 与 <strong>要点</strong></p><p>第二段</p>"
        richText "正文\n> 上曰：**可**。\n再接着讲" @?= "<p>正文</p><blockquote><p>上曰：<strong>可</strong>。</p></blockquote><p>再接着讲</p>"
    ]
