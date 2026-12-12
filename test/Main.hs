-- | 学习者模型、排课、复习排期与记录格式的测试。都是纯函数，不访问网络与模型。
module Main (main) where

import Data.Aeson (decode, encode)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), addDays, fromGregorian)
import Keine.Config (LearnerConfig (..))
import Keine.Learner
import Keine.Planner (planDay, sampleBeta)
import Keine.Taxonomy
import Keine.Types
import Keine.View (richText)
import System.Random (mkStdGen)
import Test.Tasty
import Test.Tasty.HUnit

testSettings :: LearnerConfig
testSettings = LearnerConfig{initialActual = 3.5, initialPotential = 5, stretch = 0.6, rate = 0.4, interestHalfLifeDays = 30}

taxonomy :: Taxonomy
taxonomy =
  Taxonomy
    { parts =
        [ Part "物质与能量" "" ["原子", "宇宙"]
        , Part "人类社会" "" ["财政", "政党", "民族"]
        , Part "人类历史" "" ["中国古代史", "欧洲史"]
        , Part "技术" "" ["军事技术", "水利"]
        ]
    , lenses = [Lens "史实考据" "", Lens "机制原理" "", Lens "时事解读" ""]
    }

day0 :: Day
day0 = fromGregorian 2026 12 1

moment :: Day -> Integer -> UTCTime
moment d seconds = UTCTime d (fromInteger seconds)

-- | 一课：只填排课与模型需要的字段。
mkLesson :: Text -> Day -> Text -> Double -> Maybe Text -> Lesson
mkLesson identifier d key difficulty thread =
  Lesson
    { lessonId = identifier
    , day = d
    , createdAt = moment d 0
    , plan = Plan{slot = Extend, category = key, lens = "史实考据", difficulty, actual = 3.5, potential = 5, reason = "", thread, topicHint = Nothing}
    , title = "课" <> identifier
    , subtitle = ""
    , hook = ""
    , anchor = ""
    , warmup = Warmup "" ""
    , sections = []
    , concepts = []
    , questions = []
    , summary = ""
    , next = []
    , cards = [Card "问一" "答一", Card "问二" "答二"]
    , sources = []
    , model = ""
    , inputTokens = 0
    , outputTokens = 0
    }

fb :: Day -> Text -> Felt -> Liking -> Bool -> Event
fb d identifier felt liking wantMore = Event (moment d 100) (EFeedback (Feedback identifier felt liking wantMore ""))

main :: IO ()
main = defaultMain (testGroup "keine" [learnerTests, plannerTests, reviewTests, formatTests])

learnerTests :: TestTree
learnerTests =
  testGroup
    "学习者模型"
    [ testCase "没有记录时用初始估计" do
        let learner = buildLearner testSettings day0 [] []
            band = bandFor learner "人类社会/财政"
        band.actual @?= 3.5
        band.potential @?= 5
        targetDifficulty learner band @?= 4.5
    , testCase "太容易抬高两个水平，太难压低两个水平" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            easy = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" TooEasy Fine False]) "人类社会/财政"
            hard = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" TooHard Fine False]) "人类社会/财政"
        assertBool "太容易：独立水平上升" (easy.actual > 3.5)
        assertBool "太容易：潜在水平上升" (easy.potential > 5)
        assertBool "太难：独立水平下降" (hard.actual < 3.5)
        assertBool "太难：潜在水平下降" (hard.potential < 5)
    , testCase "与估计一致的证据不移动估计" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            band = bandFor (buildLearner testSettings day0 [l] [fb day0 "a" Stretch Fine False]) "人类社会/财政"
        (band.actual, band.potential) @?= (3.5, 5)
    , testCase "持续的“正好”让难度稳步上升" do
        let go :: Int -> ([Lesson], [Event]) -> [Double]
            go 0 _ = []
            go k (ls, es) =
              let d = addDays (fromIntegral (12 - k)) day0
                  learner = buildLearner testSettings d ls es
                  target = targetDifficulty learner (bandFor learner "人类社会/财政")
                  identifier = T.pack (show k)
                  l = mkLesson identifier d "人类社会/财政" target Nothing
               in target : go (k - 1) (ls <> [l], es <> [fb d identifier JustRight Fine False])
            targets = go 12 ([], [])
        assertBool ("难度不应下降：" <> show targets) (and (zipWith (<=) targets (drop 1 targets)))
        case targets of
          first : _ -> assertBool ("难度应当上升：" <> show targets) (last targets >= first + 1)
          [] -> assertFailure "没有课"
    , testCase "一个分支的进步带动同部类的陌生分支" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            learner = buildLearner testSettings day0 [l] [fb day0 "a" TooEasy Fine False]
        assertBool "同部类的分支起点更高" ((bandFor learner "人类社会/政党").actual > 3.5)
        assertBool "其他部类只随总体小幅变化" ((bandFor learner "技术/水利").actual < (bandFor learner "人类社会/政党").actual)
    , testCase "没看提示答好抬高独立水平，看了提示答好抬高潜在水平" do
        let l = mkLesson "a" day0 "人类社会/财政" 6 Nothing
            critique hints = Event (moment day0 200) (ECritique (Critique "a" 2 hints 3 "" "" "" ""))
            alone = bandFor (buildLearner testSettings day0 [l] [critique 0]) "人类社会/财政"
            helped = bandFor (buildLearner testSettings day0 [l] [critique 2]) "人类社会/财政"
        assertBool "独立答好" (alone.actual > 3.5)
        assertBool "借助提示答好：独立水平不变" (helped.actual == 3.5)
        assertBool "借助提示答好：潜在水平上升" (helped.potential > 5)
    , testCase "同一课的反馈只算最后一次" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            events = [fb day0 "a" TooHard Meh False, Event (moment day0 500) (EFeedback (Feedback "a" TooEasy Love False ""))]
            learner = buildLearner testSettings day0 [l] events
        assertBool "按最后一次：太容易" ((bandFor learner "人类社会/财政").actual > 3.5)
        assertBool "按最后一次：很感兴趣" (interestMean (leafInterest learner "人类社会/财政") > 0.5)
    , testCase "兴趣证据随时间衰减" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            events = [fb day0 "a" TooEasy Love False]
            fresh = interestMean (leafInterest (buildLearner testSettings day0 [l] events) "人类社会/财政")
            old = interestMean (leafInterest (buildLearner testSettings (addDays 90 day0) [l] events) "人类社会/财政")
        assertBool "很感兴趣" (fresh > 0.7)
        assertBool "九十天后减弱" (old < fresh && old > 0.5)
    , testCase "想深入的课在接续之前一直挂着" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            events = [fb day0 "a" JustRight Love True]
        (buildLearner testSettings day0 [l] events).threads @?= ["a"]
        let continued = mkLesson "b" (addDays 1 day0) "人类社会/财政" 5 (Just "a")
        (buildLearner testSettings day0 [l, continued] events).threads @?= []
    ]

plannerTests :: TestTree
plannerTests =
  testGroup
    "排课"
    [ testCase "冷启动：三课分属三个部类，视角不重复，难度在区间内" do
        let learner = buildLearner testSettings day0 [] []
            plans = planDay (mkStdGen 7) taxonomy learner [] day0 [] 3
            partsOf = [(parseCategory p.category).part | p <- plans]
        length plans @?= 3
        length (nub partsOf) @?= 3
        length (nub [p.lens | p <- plans]) @?= 3
        assertBool "难度在独立水平与潜在水平之间" (all (\p -> p.difficulty >= p.actual && p.difficulty <= p.potential) plans)
        [p.slot | p <- plans] @?= [Extend, Explore, Extend]
    , testCase "冷启动时各部类被抽到的机会相近" do
        let learner = buildLearner testSettings day0 [] []
            picks = concat [[(parseCategory p.category).part | p <- planDay (mkStdGen seed) taxonomy learner [] day0 [] 1] | seed <- [1 .. 400]]
            counts = Map.fromListWith (+) [(p, 1 :: Int) | p <- picks]
        Map.size counts @?= 4
        assertBool ("分布：" <> show counts) (all (> 50) (Map.elems counts))
    , testCase "有想深入的课时先接续它，难度至少高半级" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
            learner = buildLearner testSettings day0 [l] [fb day0 "a" JustRight Love True]
            plans = planDay (mkStdGen 1) taxonomy learner [l] (addDays 1 day0) [] 3
        case plans of
          first : _ -> do
            first.slot @?= Deepen
            first.thread @?= Just "a"
            first.category @?= "人类社会/财政"
            assertBool "难度不低于上一课加半级" (first.difficulty >= 5)
          [] -> assertFailure "没有排出课"
    , testCase "兴趣明确的方向更常被拓展抽到" do
        let ls = [mkLesson (T.pack (show k)) day0 "技术/水利" 4.5 Nothing | k <- [1 .. 6 :: Int]]
            liked = [fb day0 l.lessonId JustRight Love False | l <- ls]
            learner = buildLearner testSettings (addDays 10 day0) ls liked
            picks = [p.category | seed <- [1 .. 200], p <- take 1 (planDay (mkStdGen seed) taxonomy learner ls (addDays 10 day0) [] 1)]
            share = fromIntegral (length (filter (== "技术/水利") picks)) / fromIntegral (length picks) :: Double
        assertBool ("被抽到的比例：" <> show share) (share > 0.3)
    , testCase "贝塔抽样落在 0 到 1 之间，均值接近理论值" do
        let samples = take 2000 (go (mkStdGen 3))
            go g = let (x, g') = sampleBeta g 2 6 in x : go g'
            mean = sum samples / fromIntegral (length samples)
        assertBool "范围" (all (\x -> x >= 0 && x <= 1) samples)
        assertBool ("均值 " <> show mean) (abs (mean - 0.25) < 0.02)
    ]

reviewTests :: TestTree
reviewTests =
  testGroup
    "复习"
    [ testCase "新卡片第二天到期；记得升盒、间隔加倍；忘了回到第一盒" do
        let l = mkLesson "a" day0 "人类社会/财政" 4.5 Nothing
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
    ]

formatTests :: TestTree
formatTests =
  testGroup
    "格式"
    [ testCase "记录写成 JSON 再读回来不变" do
        let events =
              [ fb day0 "a" Stretch Love True
              , Event (moment day0 1) (EAnswer (Answer "a" 2 "回答" 1))
              , Event (moment day0 2) (EReview (Review "a#0" Hazy))
              ]
        fmap (map encode) (traverse (decode . encode) events :: Maybe [Event]) @?= Just (map encode events)
    , testCase "问答按先后配对" do
        let events =
              [ Event (moment day0 1) (EAsked (Asked "a" "问一"))
              , Event (moment day0 2) (EAsked (Asked "a" "问二"))
              , Event (moment day0 3) (EReplied (Replied "a" "答一" ""))
              , Event (moment day0 4) (EAsked (Asked "b" "别的课"))
              ]
        dialogueOf events "a" @?= [("问一", Just "答一"), ("问二", Nothing)]
    , testCase "正文转义 HTML，只把 ** 转成加粗" do
        richText "<script>x</script> 与 **要点**\n\n第二段" @?= "<p>&lt;script&gt;x&lt;/script&gt; 与 <strong>要点</strong></p><p>第二段</p>"
    ]
