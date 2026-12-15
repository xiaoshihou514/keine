{- | 选题：为调度排出的每个方向各拟一个具体的题目，组成候选菜单。

备课之前先出题，有三个用处：学习者可以提前勾选，他的取舍是比事后打分更强的兴趣信号；
题目在这一步就按冷门度筛过，不至于每个领域都讲最出名的那几件事；时事类的题目先查过新闻，
有据可依。系列课的方向已经定了，不经过选题的智能体。
-}
module Keine.Topics (
  proposeMenu,
  topicsPrompt,
) where

import Data.Aeson (FromJSON (..), genericParseJSON, withObject, (.:))
import Data.IORef
import Data.List (nub, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import GHC.Generics (Generic)
import Keine.Agent
import Keine.Config
import Keine.Env
import Keine.Json (snakeOptions)
import Keine.Learner
import Keine.Log (say, warn, within)
import Keine.News (Headline (..), loadHeadlines)
import Keine.Research
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Luwu qualified as L
import Numeric (showFFloat)

-- | 智能体交来的一个题目。@index@ 是方向的序号（从 1 起）。
data Proposal = Proposal
  { index :: Int
  , title :: Text
  , pitch :: Text
  , familiarity :: Text
  , regions :: [Text]
  , era :: Maybe Text
  , topics :: [Text]
  }
  deriving stock (Show, Generic)

instance FromJSON Proposal where
  parseJSON = genericParseJSON snakeOptions

newtype Proposals = Proposals [Proposal]

instance FromJSON Proposals where
  parseJSON = withObject "Proposals" \o -> Proposals <$> o .: "candidates"

{- | 为这些方向出一份候选菜单。系列课直接沿用上一课指出的深入方向；其余交给选题的智能体。
智能体没有交卷时，这些方向仍然进菜单，只是没有定题目（备课时由作者自己选）。
-}
proposeMenu :: Env -> Snapshot -> [Plan] -> IO Menu
proposeMenu env snap plans = do
  now <- getCurrentTime
  let logger = within "选题" env.logger
      menuId = T.pack (formatTime defaultTimeLocale "%Y%m%d%H%M%S" now)
      numbered = zip [1 :: Int ..] plans
      open = [(k, p) | (k, p) <- numbered, p.thread == Nothing]
  news <- loadHeadlines env.config.news snap.day
  case news of
    Just (day, items) -> say logger ("用 " <> tshow day <> " 的报纸作引子，共 " <> tshow (length items) <> " 条")
    Nothing -> pure ()
  (proposals, modelName) <-
    if null open
      then pure (Map.empty, "")
      else do
        run <- ask env snap open (maybe [] snd news)
        case run.value of
          Just (Proposals items) -> pure (Map.fromList [(p.index, p) | p <- items], run.modelName)
          Nothing -> do
            warn logger ("没有拿到题目（" <> fromMaybe "没有交卷" run.failure <> "），这些方向留给备课时自己选题")
            pure (Map.empty, run.modelName)
  let candidate (k, plan) =
        let identifier = menuId <> "-" <> tshow k
         in case plan.thread >>= (`Map.lookup` snap.lessonMap) of
              Just previous ->
                let direction = listToMaybe [n | n <- previous.next, n.kind == "深入"]
                 in Candidate
                      { candidateId = identifier
                      , plan
                      , title = "接着《" <> previous.title <> "》往下讲"
                      , pitch = maybe previous.summary (\n -> n.title <> "：" <> n.why) direction
                      , familiarity = "系列"
                      , topics = lessonTopics previous
                      , used = False
                      }
              Nothing -> case Map.lookup k proposals of
                Just p ->
                  Candidate
                    { candidateId = identifier
                    , plan = withTopic plan p
                    , title = p.title
                    , pitch = p.pitch
                    , familiarity = p.familiarity
                    , topics = p.topics
                    , used = False
                    }
                Nothing ->
                  let category = parseCategory plan.category
                   in Candidate
                        { candidateId = identifier
                        , plan
                        , title = category.branch <> "（题目由慧音备课时选定）"
                        , pitch = plan.reason
                        , familiarity = ""
                        , topics = []
                        , used = False
                        }
  pure Menu{menuId, day = snap.day, createdAt = now, candidates = map candidate numbered, chosen = [], model = modelName}

-- | 把定好的题目写进计划；地域与时代以选题人实际给出的为准。
withTopic :: Plan -> Proposal -> Plan
withTopic plan p =
  Plan
    { slot = plan.slot
    , category = plan.category
    , lens = plan.lens
    , difficulty = plan.difficulty
    , actual = plan.actual
    , potential = plan.potential
    , reason = plan.reason
    , thread = plan.thread
    , topicHint = Just p.title
    , region = listToMaybe p.regions
    , era = case p.era of
        Just e | not (T.null e) -> Just e
        _ -> plan.era
    , pitch = Just p.pitch
    , obscurity = plan.obscurity
    , priority = plan.priority
    , seriesIndex = plan.seriesIndex
    }

ask :: Env -> Snapshot -> [(Int, Plan)] -> [Headline] -> IO (Run Proposals)
ask env snap open news = do
  let settings = env.config.topics
      lessonSettings = env.config.lesson
      regionNames = [f.name | f <- env.taxonomy.regions]
      eraNames = [f.name | f <- env.taxonomy.eras]
      wanted = sort (map fst open)
      previousTitles = [l.title | l <- snap.lessons]
      strict = snap.learner.obscurity >= 3
      schema =
        objectOf
          [
            ( "candidates"
            , required
                ( arrayOf
                    ( objectOf
                        [ ("index", required (intField "方向的序号" 1 99))
                        , ("title", required (stringField "题目：具体到一件事、一个问题或一份材料，不超过 28 个字"))
                        , ("pitch", required (stringField "一句话说明它为什么有意思、会讲清楚什么，40 到 90 字"))
                        , ("familiarity", required (choice ["冷门", "小众", "常见"] "这个题目的知名程度。冷门：一般读者几乎不会碰到；小众：内行熟悉、大众少知；常见：科普书、通识课、热门视频里常讲"))
                        , ("regions", required (arrayOf (choice regionNames "地域") 0 3 "题目实际涉及的地域；与地域无关就留空"))
                        , ("era", optional (choice eraNames "题目实际所在的时代；与时代无关就不写"))
                        , ("topics", required (arrayOf (stringField "主题词") 2 5 "两到五个主题词，例如“白银”“税制”“明代”"))
                        ]
                    )
                    (length open)
                    (length open)
                    "每个方向恰好一个题目"
                )
            )
          ]
  research <- newResearch env.http lessonSettings.pageChars lessonSettings.wikipediaLangs lessonSettings.newsMarkets settings.searchBudget settings.readBudget
  slot <- newIORef Nothing
  let tool =
        L.agentTool
          "submit_candidates"
          "提交候选题目。检查不通过时会返回问题清单，请改正后重新提交。"
          (L.jsonParams @Proposals schema)
          \_ (Proposals items) _ _ -> do
            let indices = sort [p.index | p <- items]
                problems =
                  ["序号要与方向一一对应：需要 " <> tshow wanted <> "，收到 " <> tshow indices | indices /= wanted]
                    <> ["第 " <> tshow p.index <> " 个题目以前讲过：" <> p.title | p <- items, p.title `elem` previousTitles]
                    <> ["第 " <> tshow p.index <> " 个题目太长，请控制在 28 个字以内" | p <- items, T.length p.title > 34]
                    <> ["题目重复了" | nub [p.title | p <- items] /= [p.title | p <- items]]
                    <> [ "第 " <> tshow p.index <> " 个题目「" <> p.title <> "」是常见题材。" <> obscurityDescription snap.learner.obscurity <> "。请换一个"
                       | strict
                       , p <- items
                       , p.familiarity == "常见"
                       ]
            if null problems
              then do
                writeIORef slot (Just (Proposals items))
                pure (stopResult "已收到。")
              else pure (problemsResult problems)
      nudge = "请现在用 submit_candidates 交卷，不要再检索。"
  runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) "选题" env.topicsModel systemPrompt (researchTools research <> [compiled tool]) (topicsPrompt env snap open news) nudge slot
 where
  systemPrompt =
    T.unlines
      [ "你是上白泽慧音，在寺子屋教书的历史学者，也是这位学习者的私人老师。你读得极广，最擅长从冷僻的角落里找出让人眼前一亮的题目。"
      , "现在的任务是出题：为下面每个方向各拟一个具体的题目，供学习者挑选。明天你会就他选中的题目备课。"
      , ""
      , "## 好题目的标准"
      , ""
      , "- 具体。不是“明代财政”，而是“为什么明朝的白银越多，朝廷反而越穷”；不是“德国政党”，而是某一件事、某一场争论、某一份文件。"
      , "- 他大概率没听过，但借助一课的讲解能弄懂，而且有“原来如此”的趣味。"
      , "- 有可靠的材料可查。拿不准有没有材料时，先用 search_wiki 或 search_news 查一下，不要凭印象编造事件、人物或文献。"
      , "- 每个领域最出名的那几个题材，是所有科普书和通识课都会讲的，这位学习者多半早就知道。按提示里的冷门度选题，并如实填写 familiarity。"
      , "- 方向里给出的地域与时代是取材的倾向，尽量照办；实在不合适可以偏离，并在 regions、era 里如实填写题目实际涉及的地域与时代。"
      , "- “时事解读”要以最近几个月确实发生的事为引子：先看提示里的新闻，或用 search_news 查，再决定题目。"
      , "- “史料精读”要选一份确实存在、查得到原文的材料（史书的一段、奏折、条约、法条、论文或书信），题目里点出是哪一份。"
      , "- 各个题目之间不要相似，也不要与他学过的课重复。"
      , ""
      , "检索次数有限，只在需要核实时用；要查几样东西时在同一轮里同时发出。想好之后用 submit_candidates 一次交齐。"
      ]

-- | 选题的提示：各个方向、学习者的情况、当日新闻。
topicsPrompt :: Env -> Snapshot -> [(Int, Plan)] -> [Headline] -> Text
topicsPrompt env snap open news =
  T.unlines $
    [ "今天是 " <> tshow snap.day <> "。请为下面 " <> tshow (length open) <> " 个方向各拟一个题目。"
    , ""
    , "## 方向"
    , ""
    ]
      <> concatMap direction open
      <> [ "## 冷门度"
         , ""
         , "按他以往的反馈，冷门度为 " <> num snap.learner.obscurity <> "（1 到 5）：" <> obscurityDescription snap.learner.obscurity <> "。"
         , ""
         , "## 他学过的课（不要重复；括号里是他的反馈，可以看出什么样的题目对他来说太熟）"
         , ""
         ]
      <> (if null learned then ["（还没有学过任何一课。）"] else learned)
      <> tagLines
      <> commentLines
      <> newsLines
 where
  learner = snap.learner
  num x = T.pack (showFFloat (Just 1) x "")
  direction (k, plan) =
    let category = parseCategory plan.category
        gloss = fromMaybe "" (listToMaybe [p.gloss | p <- env.taxonomy.parts, p.name == category.part])
        lensNote = maybe "" (\f -> "（" <> f.description <> "）") (findLens env.taxonomy plan.lens)
        described facets name = fromMaybe name (listToMaybe [f.name <> (if T.null f.description then "" else "（" <> f.description <> "）") | f <- facets, f.name == name])
     in [ tshow k <> ". 「" <> category.part <> "」部类下的「" <> category.branch <> "」。部类的范围：" <> gloss
        , "   视角：" <> plan.lens <> lensNote
        ]
          <> ["   地域：" <> described env.taxonomy.regions r | Just r <- [plan.region]]
          <> ["   时代：" <> described env.taxonomy.eras e | Just e <- [plan.era]]
          <> ["   难度：" <> num plan.difficulty <> "（" <> levelDescription plan.difficulty <> "）", ""]
  feedbackOf = Map.fromList [(f.lesson, f) | Event{body = EFeedback f} <- snap.events]
  learned =
    [ "- 《" <> l.title <> "》（" <> l.plan.category <> note l <> "）"
    | l <- take env.config.lesson.recentTitles (sortOn (Down . (.createdAt)) snap.lessons)
    ]
  note l = case Map.lookup l.lessonId feedbackOf of
    Nothing -> ""
    Just f ->
      "；"
        <> T.intercalate
          "、"
          ( [case f.felt of TooEasy -> "太容易"; JustRight -> "难度正好"; Stretch -> "吃力"; TooHard -> "太难"]
              <> [case k of Known -> "早就知道"; Heard -> "听说过"; Fresh -> "第一次听说" | Just k <- [f.known]]
              <> [case f.liking of Love -> "很感兴趣"; Meh -> "不太感兴趣"; Fine -> "兴趣一般"]
          )
  tagLines =
    let scored = topicInterests learner
        liked = [t | (t, m) <- scored, m >= 0.6]
        disliked = [t | (t, m) <- reverse scored, m <= 0.4]
     in if null liked && null disliked
          then []
          else
            ["", "## 他对主题的好恶（供参考，不必迁就）", ""]
              <> ["- 较感兴趣：" <> T.intercalate "、" (take 15 liked) | not (null liked)]
              <> ["- 兴趣较低：" <> T.intercalate "、" (take 10 disliked) | not (null disliked)]
  commentLines = case take 8 learner.comments of
    [] -> []
    comments -> ["", "## 他最近的留言", ""] <> ["- " <> tshow d <> "：" <> c | (d, _, c) <- comments]
  newsLines = case news of
    [] -> []
    items ->
      ["", "## 最近的新闻（来自当日的报纸，可作“时事解读”的引子；其他视角也可以借用）", ""]
        <> ["- " <> h.headline <> (if T.null h.region then "" else "〔" <> h.region <> "〕") <> (if T.null h.lead then "" else "：" <> h.lead) | h <- items]
