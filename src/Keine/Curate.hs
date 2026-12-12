{- | 备课：按计划（'Plan'）由一个陆吾智能体检索资料、写成一课。

智能体先在分支与视角里选定一个具体的题目，用维基百科与新闻检索、细读材料，最后用 @submit_lesson@
交卷。交卷时检查结构、篇幅、中文比例、标题是否与旧课重复，以及参考资料是否出自本次的检索；
没通过的以工具错误返回，模型改正后重交。主模型没有交卷时换备用模型重跑。
-}
module Keine.Curate (
  prepareLesson,
  lessonPrompt,
) where

import Data.Aeson (FromJSON (..), Value, genericParseJSON)
import Data.IORef
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Keine.Agent
import Keine.Config
import Keine.Env
import Keine.Json (snakeOptions)
import Keine.Learner
import Keine.Log (within)
import Keine.Research
import Keine.Store (reserveLessonId, saveLesson)
import Keine.Taxonomy
import Keine.Text (chineseRatio, hanCount, tshow)
import Keine.Types
import Luwu qualified as L
import Numeric (showFFloat)

-- | 模型交来的一课（还没有编号与计划）。
data Draft = Draft
  { title :: Text
  , subtitle :: Text
  , hook :: Text
  , anchor :: Text
  , warmup :: Warmup
  , sections :: [Section]
  , concepts :: [Concept]
  , questions :: [QuestionDraft]
  , summary :: Text
  , next :: [Next]
  , cards :: [Card]
  , sources :: [Source]
  }
  deriving stock (Show, Generic)

instance FromJSON Draft where
  parseJSON = genericParseJSON snakeOptions

data QuestionDraft = QuestionDraft
  { prompt :: Text
  , hints :: [Text]
  , answer :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON QuestionDraft where
  parseJSON = genericParseJSON snakeOptions

lessonSchema :: Value
lessonSchema =
  objectOf
    [ ("title", required (stringField "标题：具体、有吸引力的一句话，不超过 24 个字"))
    , ("subtitle", required (stringField "副题：一句话点明本课要回答的问题"))
    , ("hook", required (stringField "引子：150 到 400 字，一个反直觉的事实、谜题、场景或真实的争议"))
    , ("anchor", required (stringField "已知锚点：从学习者大概率已经知道的东西出发，100 到 250 字"))
    , ("warmup", required (objectOf [("question", required (stringField "读正文前先猜一猜的问题")), ("reveal", required (stringField "读完后揭晓的答案与解释，80 到 200 字"))]))
    , ( "sections"
      , required
          ( arrayOf
              (objectOf [("heading", required (stringField "小标题：概括本节内容的短句")), ("body", required (stringField "正文，段落之间空一行")), ("margin", required (stringField "旁批：页边的一两句支架，类比、提醒或背景，不超过 120 字"))])
              3
              7
              "正文各节，由浅入深"
          )
      )
    , ("concepts", required (arrayOf (objectOf [("term", required (stringField "术语")), ("explanation", required (stringField "一两句解释"))]) 3 8 "关键概念"))
    , ( "questions"
      , required
          ( arrayOf
              (objectOf [("prompt", required (stringField "题目")), ("hints", required (arrayOf (stringField "提示") 2 3 "渐进提示，一条比一条具体")), ("answer", required (stringField "参考答案的要点"))])
              3
              3
              "恰好三道思考题，依次为：理解、分析、迁移"
          )
      )
    , ("summary", required (stringField "一句话总结本课最重要的认识"))
    , ("next", required (arrayOf (objectOf [("title", required (stringField "方向")), ("why", required (stringField "为什么值得看")), ("kind", required (choice ["深入", "旁通"] "深入：同一问题更深一层；旁通：连到另一领域的相似问题"))]) 2 4 "延伸方向"))
    , ("cards", required (arrayOf (objectOf [("front", required (stringField "需要回想的问题")), ("back", required (stringField "简短的答案"))]) 2 4 "复习卡片"))
    , ("sources", required (arrayOf (objectOf [("title", required (stringField "标题")), ("url", required (stringField "地址，必须来自本次检索结果或读过的网页"))]) 2 10 "参考资料"))
    ]

-- | 按计划备一课。成功时返回已保存的课。
prepareLesson :: Env -> Snapshot -> Plan -> IO (Either Text Lesson)
prepareLesson env snap plan = do
  identifier <- reserveId
  let label = "备课·" <> identifier
      logger = within label env.logger
      settings = env.config.lesson
      system = systemPrompt env
      prompt = lessonPrompt env snap plan
      nudge = "请现在就用 submit_lesson 交卷：根据已经读过的材料写完这一课，不要再检索。"
      attempt chosen = do
        research <- newResearch env.http settings.pageChars settings.wikipediaLangs settings.newsMarkets settings.searchBudget settings.readBudget
        slot <- newIORef Nothing
        let tools = researchTools research <> [compiled (submitTool research slot)]
        runAgent (runner env Nothing settings.maxTurns settings.timeoutMinutes) label chosen system tools prompt nudge slot
  run <- withFallback logger env.primary env.fallback attempt
  case run.value of
    Nothing -> pure (Left (maybe "没有交卷" ("没有交卷：" <>) run.failure))
    Just draft -> do
      now <- getCurrentTime
      let lesson = assemble identifier snap.day now plan run draft
      saveLesson env.store lesson
      pure (Right lesson)
 where
  reserveId = reserveLessonId env.store snap.day
  previousTitles = [l.title | l <- snap.lessons]

  submitTool research slot =
    L.agentTool
      "submit_lesson"
      "交卷：提交写好的一课。检查不通过时会返回问题清单，请改正后重新提交。"
      (L.jsonParams lessonSchema)
      \_ draft _ _ -> do
        sourceIssues <- sourceProblems research draft.sources
        case checkDraft env.config.lesson previousTitles draft <> sourceIssues of
          [] -> do
            writeIORef slot (Just draft)
            pure (stopResult "已收到，这一课备好了。")
          problems -> pure (problemsResult problems)

-- | 交卷的检查：结构、篇幅、中文比例与重复。
checkDraft :: LessonConfig -> [Text] -> Draft -> [Text]
checkDraft settings previousTitles draft =
  [ "标题太长（" <> tshow (T.length draft.title) <> " 个字），请控制在 24 个字以内" | T.length draft.title > 30 ]
    <> [ "这个标题以前用过：" <> draft.title | draft.title `elem` previousTitles ]
    <> [ "正文共 " <> tshow bodyHan <> " 个汉字，少于要求的 " <> tshow settings.minChars | bodyHan < settings.minChars ]
    <> [ "正文共 " <> tshow bodyHan <> " 个汉字，超过上限 " <> tshow settings.maxChars <> "，请精简" | bodyHan > settings.maxChars ]
    <> [ "第 " <> tshow k <> " 节太短（" <> tshow (hanCount s.body) <> " 个汉字），每节至少 120 个汉字" | (k, s) <- zip [1 :: Int ..] draft.sections, hanCount s.body < 120 ]
    <> [ "第 " <> tshow k <> " 节缺少旁批" | (k, s) <- zip [1 :: Int ..] draft.sections, T.null (T.strip s.margin) ]
    <> [ "思考题必须恰好三道（理解、分析、迁移）" | length draft.questions /= 3 ]
    <> [ "第 " <> tshow k <> " 道思考题的提示要有两三条" | (k, q) <- zip [1 :: Int ..] draft.questions, length q.hints < 2 || length q.hints > 3 ]
    <> [ "引子太短，请写 150 字以上" | hanCount draft.hook < 100 ]
    <> [ "中文比例过低（" <> tshow (round (ratio * 100) :: Int) <> "%），请用中文写作，外文只在括注里出现" | ratio < 0.5 ]
    <> [ "这些词是空话，请删去或改写：" <> T.intercalate "、" cliches | not (null cliches) ]
 where
  bodyHan = sum [hanCount s.body | s <- draft.sections]
  everything = T.unwords ([draft.title, draft.subtitle, draft.hook, draft.anchor, draft.summary] <> [s.body | s <- draft.sections])
  ratio = chineseRatio everything
  cliches = nub [c | c <- ["值得注意的是", "总而言之", "综上所述", "在当今社会", "发人深省", "意义深远", "不言而喻", "众所周知", "鲁棒", "赋能", "抓手"], c `T.isInfixOf` everything]

assemble :: Text -> Day -> UTCTime -> Plan -> Run Draft -> Draft -> Lesson
assemble identifier day now plan run draft =
  Lesson
    { lessonId = identifier
    , day
    , createdAt = now
    , plan
    , title = draft.title
    , subtitle = draft.subtitle
    , hook = draft.hook
    , anchor = draft.anchor
    , warmup = draft.warmup
    , sections = draft.sections
    , concepts = draft.concepts
    , questions = [Question{level, prompt = q.prompt, hints = q.hints, answer = q.answer} | (level, q) <- zip questionLevels draft.questions]
    , summary = draft.summary
    , next = draft.next
    , cards = draft.cards
    , sources = draft.sources
    , model = run.modelName
    , inputTokens = run.inputTokens
    , outputTokens = run.outputTokens
    }

systemPrompt :: Env -> Text
systemPrompt env =
  T.unlines
    [ "你是上白泽慧音，在寺子屋教书的历史学者，也是这位学习者的私人老师。你博览群书，讲课清楚、具体、有趣，从不说空话。"
    , "你的任务是按备课提示写一课，交给学习者每天阅读、思考、作答。"
    , ""
    , env.pedagogy
    , ""
    , "## 工具"
    , ""
    , "- search_wikipedia、read_wikipedia：检索与细读维基百科，可选多种语言；"
    , "- search_news：检索最近的新闻报道；"
    , "- read_page：细读检索结果中的网页；"
    , "- submit_lesson：交卷。"
    , ""
    , "工作顺序：先根据提示选定一个具体的题目；检索，细读至少两个最相关的来源；然后一次写完，用 submit_lesson 交卷。检索和细读都有次数上限，不要漫无目的地查。"
    ]

-- | 备课提示：计划、学习者的水平与兴趣、学过的课、留言。
lessonPrompt :: Env -> Snapshot -> Plan -> Text
lessonPrompt env snap plan =
  T.unlines $
    [ "今天是 " <> tshow snap.day <> "。请备一课。"
    , ""
    , "## 这一课的安排"
    , ""
    , "- 课表角色：" <> slotName plan.slot <> "（" <> slotGloss plan.slot <> "）。" <> plan.reason
    , "- 方向：「" <> category.part <> "」部类下的「" <> category.branch <> "」。部类的范围：" <> partGloss <> "。"
    , "- 视角：" <> plan.lens <> "——" <> lensDescription <> "。"
    , "- 目标难度：" <> num plan.difficulty <> "（" <> levelDescription plan.difficulty <> "）。"
    , "- 学习者在这个方向上的估计：独立水平约 " <> num plan.actual <> "（" <> levelLabel plan.actual <> "），借助支架能达到约 " <> num plan.potential <> "（" <> levelLabel plan.potential <> "）。"
    , "  按目标难度写：低于独立水平的内容一笔带过，高于潜在水平的内容不展开。旁批与提示就是让他从独立水平够到目标难度的支架。"
    ]
      <> topicLines
      <> threadLines
      <> [ ""
         , "## 他学过的课（不要重复，可以引用作锚点）"
         , ""
         ]
      <> (if null recent then ["（还没有学过任何一课。）"] else recent)
      <> masteredLines
      <> commentLines
      <> interestLines
      <> [ ""
         , "## 要求"
         , ""
         , "1. 先在这个方向与视角里选定一个具体的题目：他大概率不知道，但借助本课的支架能理解，而且有“原来如此”的趣味。题目不必是热门话题，冷门而有意思的更好。"
         , "2. 检索并细读材料。时事视角先用 search_news 查最近几个月的报道。"
         , "3. 按教学法写完整的一课：正文 " <> tshow env.config.lesson.minChars <> " 到 " <> tshow env.config.lesson.maxChars <> " 个汉字，分 3 到 7 节，每节附旁批；三道思考题依次为理解、分析、迁移。"
         , "4. 用 submit_lesson 交卷。"
         ]
 where
  category = parseCategory plan.category
  partGloss = maybe "" (.gloss) (lookupPart category.part)
  lookupPart name = case [p | p <- env.taxonomy.parts, p.name == name] of
    p : _ -> Just p
    [] -> Nothing
  lensDescription = maybe "" (.description) (findLens env.taxonomy plan.lens)
  num x = T.pack (showFFloat (Just 1) x "")

  topicLines = case plan.topicHint of
    Just topic -> ["- 学习者点名要学：" <> topic <> "。以此为题，按上面的难度与视角来讲。"]
    Nothing -> []

  threadLines = case plan.thread >>= (`Map.lookup` snap.lessonMap) of
    Nothing -> []
    Just previous ->
      [ ""
      , "## 接续的上一课"
      , ""
      , "学习者读完《" <> previous.title <> "》（" <> previous.subtitle <> "）后表示想深入。上一课的要点：" <> previous.summary
      , "上一课的关键概念：" <> T.intercalate "、" [c.term | c <- previous.concepts] <> "。"
      , "上一课建议的深入方向：" <> T.intercalate "；" [n.title <> "（" <> n.why <> "）" | n <- previous.next, n.kind == "深入"] <> "。"
      ]
        <> ["他对上一课的留言：" <> c | (_, lid, c) <- snap.learner.comments, lid == previous.lessonId]
        <> ["这一课不要重讲上一课，直接从上一课的终点出发，往更深一层走。"]

  recent =
    [ "- " <> tshow l.day <> "《" <> l.title <> "》（" <> l.plan.category <> "，难度 " <> num l.plan.difficulty <> feltNote l <> "）"
    | l <- take env.config.lesson.recentTitles (sortOn (Down . (.createdAt)) snap.lessons)
    ]
  feltNote l = case [f | Event{body = EFeedback f} <- reverse snap.events, f.lesson == l.lessonId] of
    f : _ -> "，他觉得" <> feltText f.felt <> likingText f.liking
    [] -> ""
  feltText = \case
    TooEasy -> "太容易"
    JustRight -> "难度正好"
    Stretch -> "吃力但跟得上"
    TooHard -> "太难"
  likingText = \case
    Love -> "、很感兴趣"
    Fine -> ""
    Meh -> "、不太感兴趣"

  masteredLines =
    case [card | (_, state) <- masteredCards snap.learner, Just l <- [Map.lookup state.lesson snap.lessonMap], card <- take 1 (drop state.index l.cards)] of
      [] -> []
      cards -> ["", "## 他已经牢固记住的内容（可以直接当作已知）", ""] <> ["- " <> c.front <> "：" <> c.back | c <- take 20 cards]

  commentLines = case take 8 snap.learner.comments of
    [] -> []
    comments -> ["", "## 他最近的留言（据此调整写法）", ""] <> ["- " <> tshow d <> "：" <> c | (d, _, c) <- comments]

  interestLines =
    let scored = [(p.name, interestMean (partInterestOf snap.learner p.name)) | p <- env.taxonomy.parts, hasEvidence p.name]
        hasEvidence name = Map.member name snap.learner.partLikes
        top = take 3 (sortOn (Down . snd) scored)
        bottom = take 2 (sortOn snd scored)
     in if null scored
          then []
          else
            [ ""
            , "## 他的兴趣概况（可用于挑选例子与类比）"
            , ""
            , "- 较感兴趣的部类：" <> T.intercalate "、" (map fst top)
            , "- 兴趣较低的部类：" <> T.intercalate "、" (map fst bottom)
            ]
