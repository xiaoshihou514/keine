{- | 备课：按计划（'Plan'）由一个陆吾智能体检索资料、写成一课，再由另一个模型审稿。

题目通常已经在选题时定好（计划里的 @topicHint@）；没有定的，作者自己在分支与视角里选。作者用
维基百科、维基文库与新闻检索、细读材料，最后用 @submit_lesson@ 交卷。交卷时分两步检查：

1. 程序检查结构、篇幅、中文比例、空话、标题是否与旧课重复，以及参考资料是否出自本次的检索；
2. 审稿人（默认是备用模型）对照作者读过的材料，估计成稿的难度，指出与材料矛盾或引文不符之处。
   难度与目标相差太多、或有必须改的问题时退回；审稿有轮数上限，最后一轮的意见只记录。

被退回后只需改少数句子时，作者用 @amend_lesson@ 给出要替换的片段，不必重交整课：一课有四五千个
输出词元，为了改三句话重写一遍，代价是原来的两倍。

审稿人估计的难度记在课里，学习者的反馈按它来解读（见 'lessonDifficulty'）。
主模型没有交卷时换备用模型重跑。
-}
module Keine.Curate (
  prepareLesson,
  lessonPrompt,

  -- * 修改交过的稿子
  Draft (..),
  Edit (..),
  applyEdits,
) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), Value, genericParseJSON)
import Data.IORef
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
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
import Keine.Log (say, warn, within)
import Keine.Planner (chainOf)
import Keine.Research
import Keine.Store (appendEvent, reserveLessonId, saveLesson)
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
  , summary :: Text
  , next :: [Next]
  , cards :: [Card]
  , sources :: [Source]
  , tags :: Tags
  , recalled :: Maybe [Text]
  }
  deriving stock (Show, Generic)

instance FromJSON Draft where
  parseJSON = genericParseJSON snakeOptions

lessonSchema :: Taxonomy -> Value
lessonSchema taxonomy =
  objectOf
    [ ("title", required (stringField "标题：具体、有吸引力的一句话，不超过 24 个字"))
    , ("subtitle", required (stringField "副题：一句话点明本课要回答的问题"))
    , ("hook", required (stringField "引子：150 到 400 字，一个反直觉的事实、谜题、场景或真实的争议"))
    , ("anchor", required (stringField "已知锚点：从学习者大概率已经知道的东西出发，100 到 250 字"))
    , ("warmup", required (objectOf [("question", required (stringField "读正文前先猜一猜的问题")), ("reveal", required (stringField "读完后揭晓的答案与解释，80 到 200 字"))]))
    , ( "sections"
      , required
          ( arrayOf
              (objectOf [("heading", required (stringField "小标题：概括本节内容的短句")), ("body", required (stringField "正文，段落之间空一行；引用原始材料的段落以“> ”开头")), ("margin", required (stringField "旁批：页边的一两句支架，类比、提醒或背景，不超过 120 字"))])
              3
              7
              "正文各节，由浅入深"
          )
      )
    , ("concepts", required (arrayOf (objectOf [("term", required (stringField "术语")), ("explanation", required (stringField "一两句解释"))]) 3 8 "关键概念"))
    , ("summary", required (stringField "一句话总结本课最重要的认识"))
    , ("next", required (arrayOf (objectOf [("title", required (stringField "方向")), ("why", required (stringField "为什么值得看")), ("kind", required (choice ["深入", "旁通"] "深入：同一问题更深一层；旁通：连到另一领域的相似问题"))]) 2 4 "延伸方向，至少有一个“深入”"))
    , ("cards", required (arrayOf (objectOf [("front", required (stringField "需要回想的问题")), ("back", required (stringField "简短的答案"))]) 2 4 "复习卡片"))
    , ("sources", required (arrayOf (objectOf [("title", required (stringField "标题")), ("url", required (stringField "地址，必须来自本次检索结果或读过的网页"))]) 2 10 "参考资料"))
    , ( "tags"
      , required
          ( objectOf
              [ ("regions", required (arrayOf (choice [f.name | f <- taxonomy.regions] "地域") 0 3 "本课实际涉及的地域；与地域无关就留空"))
              , ("era", optional (choice [f.name | f <- taxonomy.eras] "本课实际所在的时代；与时代无关就不写"))
              , ("topics", required (arrayOf (stringField "主题词") 2 5 "两到五个主题词，例如“白银”“税制”“明代”"))
              ]
          )
      )
    , ("recalled", optional (arrayOf (stringField "卡片编号") 0 4 "正文里重新用到了哪些“该复习的内容”，填它们的编号；没有用到就留空"))
    ]

-- | 对上一次交的稿子的一处修改：把 @find@ 换成 @replace@。
data Edit = Edit
  { find :: Text
  , replace :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON Edit where
  parseJSON = genericParseJSON snakeOptions

newtype Amendment = Amendment {edits :: [Edit]}
  deriving stock (Show, Generic)

instance FromJSON Amendment where
  parseJSON = genericParseJSON snakeOptions

{- | 把修改用到稿子的各段文字上（引子、锚点、各节正文与旁批、概念解释、总结、揭晓、卡片）。
片段在全稿里找不到时报告出来，其余照改。
-}
applyEdits :: [Edit] -> Draft -> (Draft, [Text])
applyEdits changes draft = (amended, missing)
 where
  texts = [draft.hook, draft.anchor, draft.summary, draft.warmup.reveal] <> concat [[s.body, s.margin] | s <- draft.sections] <> [c.explanation | c <- draft.concepts] <> [c.back | c <- draft.cards]
  usable = [e | e <- changes, not (T.null e.find), any (e.find `T.isInfixOf`) texts]
  missing = [T.take 40 e.find | e <- changes, T.null e.find || not (any (e.find `T.isInfixOf`) texts)]
  fix text = foldl (\t e -> T.replace e.find e.replace t) text usable
  amended =
    Draft
      { title = draft.title
      , subtitle = draft.subtitle
      , hook = fix draft.hook
      , anchor = fix draft.anchor
      , warmup = Warmup draft.warmup.question (fix draft.warmup.reveal)
      , sections = [Section s.heading (fix s.body) (fix s.margin) | s <- draft.sections]
      , concepts = [Concept c.term (fix c.explanation) | c <- draft.concepts]
      , summary = fix draft.summary
      , next = draft.next
      , cards = [Card c.front (fix c.back) | c <- draft.cards]
      , sources = draft.sources
      , tags = draft.tags
      , recalled = draft.recalled
      }

-- | 审稿人的结论。
data Opinion = Opinion
  { difficulty :: Double
  , issues :: [Issue]
  , advice :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON Opinion where
  parseJSON = genericParseJSON snakeOptions

data Issue = Issue
  { quote :: Text
  , problem :: Text
  , serious :: Bool
  }
  deriving stock (Show, Generic)

instance FromJSON Issue where
  parseJSON = genericParseJSON snakeOptions

-- | 按计划备一课。成功时返回已保存的课。
prepareLesson :: Env -> Snapshot -> Plan -> IO (Either Text Lesson)
prepareLesson env snap plan = do
  identifier <- reserveLessonId env.store snap.day
  let label = "备课·" <> identifier
      logger = within label env.logger
      settings = env.config.lesson
      due = dueConcepts snap
      prompt = lessonPrompt env snap plan due
      nudge = "请现在就用 submit_lesson 交卷：根据已经读过的材料写完这一课，不要再检索。"
      attempt chosen = do
        research <- newResearch env.http settings.pageChars settings.wikipediaLangs settings.newsMarkets settings.searchBudget settings.readBudget
        slot <- newIORef Nothing
        rounds <- newIORef (0 :: Int)
        pending <- newIORef Nothing
        let judge = judgeDraft label research slot rounds pending
            tools = researchTools research <> [compiled (submitTool judge), compiled (amendTool judge pending)]
        runAgent (runner env Nothing settings.maxTurns settings.timeoutMinutes) label chosen (systemPrompt env) tools prompt nudge slot
  run <- withFallback logger env.primary env.fallback attempt
  case run.value of
    Nothing -> pure (Left (maybe "没有交卷" ("没有交卷：" <>) run.failure))
    Just (draft, verdict) -> do
      now <- getCurrentTime
      let offered = map fst due
          recalled = [c | c <- fromMaybe [] draft.recalled, c `elem` offered]
          lesson = assemble identifier snap.day now plan run draft verdict recalled
      saveLesson env.store lesson
      -- 正文里重新用到的旧内容：把它们的下次复习往后推。
      forM_ recalled \card -> appendEvent env.store (EReview Review{card, recall = Seen})
      pure (Right lesson)
 where
  previousTitles = [l.title | l <- snap.lessons]

  submitTool judge =
    L.agentTool
      "submit_lesson"
      "交卷：提交写好的一课。先由程序检查，再由审稿人审读；不通过时会返回问题清单。"
      (L.jsonParams @Draft (lessonSchema env.taxonomy))
      \_ draft _ _ -> judge draft

  amendTool judge pending =
    L.agentTool
      "amend_lesson"
      "修改上一次交的稿子：给出要替换的原文片段和改成什么，其余部分保持不变。只用于改少数句子；要调整难度或重写某一节，请重新 submit_lesson。"
      ( L.jsonParams @Amendment
          ( objectOf
              [
                ( "edits"
                , required
                    ( arrayOf
                        (objectOf [("find", required (stringField "原文里的片段，照抄，要足够长以免认错地方")), ("replace", required (stringField "改成什么；留空表示删去"))])
                        1
                        12
                        "修改"
                    )
                )
              ]
          )
      )
      \_ (Amendment changes) _ _ -> do
        previous <- readIORef pending
        case previous of
          Nothing -> pure (L.errorToolResult "还没有可以修改的稿子，请先用 submit_lesson 交卷。")
          Just draft -> case applyEdits changes draft of
            (_, missing@(_ : _)) -> pure (problemsResult ["这些片段在上一次的稿子里找不到，请照抄原文：" <> T.intercalate "；" missing])
            (amended, []) -> judge amended

  -- 交来的稿子（整课或改过的）：先由程序检查，再审稿。
  judgeDraft label research slot rounds pending draft = do
    sourceIssues <- sourceProblems research draft.sources
    case checkDraft env.config.lesson previousTitles draft <> sourceIssues of
      [] -> do
        writeIORef pending (Just draft)
        done <- readIORef rounds
        let settings = env.config.review
        if not settings.enabled || done >= settings.maxRounds
          then accept draft Nothing
          else do
            modifyIORef' rounds (+ 1)
            opinion <- reviewDraft env label research plan draft
            case opinion of
              Nothing -> accept draft Nothing
              Just (o, modelName) -> do
                let verdict = Verdict{measured = o.difficulty, notes = [i.quote <> "——" <> i.problem | i <- o.issues], model = modelName, rounds = done + 1}
                    gap = o.difficulty - plan.difficulty
                    offTarget = abs gap > settings.tolerance
                    mustFix = [i | i <- o.issues, i.serious]
                    lastRound = done + 1 >= settings.maxRounds
                if (offTarget || not (null mustFix)) && not lastRound
                  then
                    pure . L.errorToolResult . T.unlines $
                      ( if offTarget
                          then ["审稿没有通过。审稿人估计本课的难度是 " <> num o.difficulty <> "，目标是 " <> num plan.difficulty <> "：请" <> (if gap > 0 then "讲浅一些" else "讲深一些") <> "，改好后重新 submit_lesson。" <> o.advice]
                          else ["稿子已经收下，只差下面几句要改。请调用 amend_lesson，逐条给出要替换的原文片段（find）和改成什么（replace）。不要重新调用 submit_lesson，不要重写整课。"]
                      )
                        <> ["- 这句话与你读过的材料不符，请核实后改正或删去：「" <> i.quote <> "」——" <> i.problem | i <- mustFix]
                  else accept draft (Just verdict)
      problems -> pure (problemsResult problems)
   where
    accept final verdict = do
      writeIORef slot (Just (final, verdict))
      pure (stopResult "已收到，这一课备好了。")

  num x = T.pack (showFFloat (Just 1) x "")

-- | 审稿：估计难度，指出没有依据的说法。审稿人没有交卷时返回空，这一课不经审稿直接收下。
reviewDraft :: Env -> Text -> Research -> Plan -> Draft -> IO (Maybe (Opinion, Text))
reviewDraft env label research plan draft = do
  let settings = env.config.review
      logger = within label env.logger
  read' <- material research settings.materialChars
  slot <- newIORef Nothing
  let tool =
        L.agentTool
          "submit_review"
          "提交审稿意见。"
          ( L.jsonParams @Opinion
              ( objectOf
                  [ ("difficulty", required (numberField "按难度刻度估计这一课实际的难度，1 到 10，可以用半级" 1 10))
                  , ( "issues"
                    , required
                        ( arrayOf
                            ( objectOf
                                [ ("quote", required (stringField "正文里的原句（照抄，不超过 60 字）"))
                                , ("problem", required (stringField "问题：材料里是怎么说的，讲义错在哪里；或者你为什么认为它可疑"))
                                , ("serious", required (boolField "是否必须改。只有两种情况为真：讲义的说法与材料明确矛盾；标作引文的文字与材料里的原文不一致。其余一律为假"))
                                ]
                            )
                            0
                            5
                            "与材料矛盾、引文不符，或你有把握认为有误的具体说法，最多五条；没有就留空"
                        )
                    )
                  , ("advice", required (stringField "若难度与目标不符，一两句话说明怎样调整（哪些地方讲得太浅或太深）；相符则留空"))
                  ]
              )
          )
          \_ opinion _ _ -> do
            writeIORef slot (Just opinion)
            pure (stopResult "已收到。")
      system =
        T.unlines
          [ "你是一位严格的审稿人，审读一篇写给成年学习者的讲义。你做两件事："
          , "一、按下面的难度刻度，估计这篇讲义实际的难度。看的是术语的密度、推理的步数、默认读者已有多少背景知识，不看题目听上去深不深。"
          , "二、对照作者读过的材料核对事实。要找的是错误，不是“没有出处”：给你的材料只是节选，作者读到的更多，他也可以使用学界公认的知识。所以："
          , "　　- 讲义的数字、日期、人名、因果与材料明确矛盾的，提出来，标为必须改；"
          , "　　- 讲义里标作引文的文字（原始材料的原话）与材料里的原文不一致的，提出来，标为必须改；"
          , "　　- 材料里没有提到、但你凭自己的知识有把握认为有误的，可以提出来，不标为必须改；"
          , "　　- 仅仅是材料节选里没有提到的说法，不要提。"
          , "不要评价文笔，不要提修辞上的建议。用 submit_review 提交。"
          , ""
          , "## 难度刻度"
          , ""
          , T.unlines [tshow n <> "：" <> levelDescription (fromIntegral n) | n <- [1 .. 10 :: Int]]
          ]
      prompt =
        T.unlines
          [ "这篇讲义的目标难度是 " <> T.pack (showFFloat (Just 1) plan.difficulty "") <> "。"
          , ""
          , "## 讲义"
          , ""
          , draftText draft
          , ""
          , "## 作者读过的材料（节选）"
          , ""
          , if T.null read' then "（作者没有留下读过的材料。）" else read'
          ]
  run <- runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) (label <> "·审稿") env.reviewModel system [compiled tool] prompt "请现在用 submit_review 提交。" slot
  case run.value of
    Just opinion -> do
      say logger ("审稿人估计难度 " <> T.pack (showFFloat (Just 1) opinion.difficulty "") <> "（目标 " <> T.pack (showFFloat (Just 1) plan.difficulty "") <> "），指出 " <> tshow (length opinion.issues) <> " 处问题，其中必须改的 " <> tshow (length (filter (.serious) opinion.issues)) <> " 处")
      pure (Just (opinion, run.modelName))
    Nothing -> do
      warn logger "审稿人没有交卷，这一课不经审稿收下"
      pure Nothing

draftText :: Draft -> Text
draftText d =
  T.unlines $
    ["《" <> d.title <> "》" <> d.subtitle, "", d.hook, "", d.anchor, ""]
      <> concat [[s.heading, s.body, "（旁批：" <> s.margin <> "）", ""] | s <- d.sections]
      <> ["关键概念：" <> T.intercalate "；" [c.term <> "：" <> c.explanation | c <- d.concepts], "总结：" <> d.summary]

-- | 交卷的检查：结构、篇幅、中文比例与重复。
checkDraft :: LessonConfig -> [Text] -> Draft -> [Text]
checkDraft settings previousTitles draft =
  [ "标题太长（" <> tshow (T.length draft.title) <> " 个字），请控制在 24 个字以内" | T.length draft.title > 30 ]
    <> [ "这个标题以前用过：" <> draft.title | draft.title `elem` previousTitles ]
    <> [ "正文共 " <> tshow bodyHan <> " 个汉字，少于要求的 " <> tshow settings.minChars | bodyHan < settings.minChars ]
    <> [ "正文共 " <> tshow bodyHan <> " 个汉字，超过上限 " <> tshow settings.maxChars <> "，请精简" | bodyHan > settings.maxChars ]
    <> [ "第 " <> tshow k <> " 节太短（" <> tshow (hanCount s.body) <> " 个汉字），每节至少 120 个汉字" | (k, s) <- zip [1 :: Int ..] draft.sections, hanCount s.body < 120 ]
    <> [ "第 " <> tshow k <> " 节缺少旁批" | (k, s) <- zip [1 :: Int ..] draft.sections, T.null (T.strip s.margin) ]
    <> [ "引子太短，请写 150 字以上" | hanCount draft.hook < 100 ]
    <> [ "延伸方向里至少要有一个“深入”" | not (any (\n -> n.kind == "深入") draft.next) ]
    <> [ "中文比例过低（" <> tshow (round (ratio * 100) :: Int) <> "%），请用中文写作，外文只在括注与引文里出现" | ratio < 0.5 ]
    <> [ "这些词是空话，请删去或改写：" <> T.intercalate "、" cliches | not (null cliches) ]
 where
  bodyHan = sum [hanCount s.body | s <- draft.sections]
  everything = T.unwords ([draft.title, draft.subtitle, draft.hook, draft.anchor, draft.summary] <> [s.body | s <- draft.sections])
  ratio = chineseRatio everything
  cliches = nub [c | c <- ["值得注意的是", "总而言之", "综上所述", "在当今社会", "发人深省", "意义深远", "不言而喻", "众所周知", "鲁棒", "赋能", "抓手"], c `T.isInfixOf` everything]

assemble :: Text -> Day -> UTCTime -> Plan -> Run (Draft, Maybe Verdict) -> Draft -> Maybe Verdict -> [Text] -> Lesson
assemble identifier day now plan run draft verdict recalled =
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
    , summary = draft.summary
    , next = draft.next
    , cards = draft.cards
    , sources = draft.sources
    , model = run.modelName
    , inputTokens = run.inputTokens
    , outputTokens = run.outputTokens
    , tags = Just draft.tags
    , review = verdict
    , recalled = if null recalled then Nothing else Just recalled
    }

-- | 今天该复习的内容：到期卡片的编号与文字，最多八条。
dueConcepts :: Snapshot -> [(Text, Text)]
dueConcepts snap =
  take
    8
    [ (identifier, card.front <> " —— " <> card.back)
    | (identifier, state) <- dueCards snap.day snap.learner
    , Just l <- [Map.lookup state.lesson snap.lessonMap]
    , card <- take 1 (drop state.index l.cards)
    ]

systemPrompt :: Env -> Text
systemPrompt env =
  T.unlines
    [ "你是上白泽慧音，在寺子屋教书的历史学者，也是这位学习者的私人老师。你博览群书，讲课清楚、具体、有趣，从不说空话。"
    , "你的任务是按备课提示写一课，交给学习者阅读。"
    , ""
    , env.pedagogy
    , ""
    , "## 工具"
    , ""
    , "- search_wiki、read_wiki：检索与细读维基百科（site 填“百科”）或维基文库里的原始文献（site 填“文库”），可选多种语言；"
    , "- search_news：检索最近的新闻报道；"
    , "- read_page：细读检索结果中的网页；"
    , "- submit_lesson：交卷。交上去的稿子会有审稿人对照你读过的材料核对事实、估计难度；"
    , "- amend_lesson：被指出问题后，只改少数句子时用它给出要替换的片段，不必重交整课。"
    , ""
    , "工作顺序：检索，细读至少两个最相关的来源；然后一次写完，用 submit_lesson 交卷。检索和细读都有次数上限，不要漫无目的地查。"
    , "轮数也有上限：需要查几样东西时，在同一轮里同时发出多个检索或细读（它们会并行执行），不要一轮只查一样。"
    ]

-- | 备课提示：计划、学习者的水平与兴趣、学过的课、该复习的内容、留言。
lessonPrompt :: Env -> Snapshot -> Plan -> [(Text, Text)] -> Text
lessonPrompt env snap plan due =
  T.unlines $
    [ "今天是 " <> tshow snap.day <> "。请备一课。"
    , ""
    , "## 这一课的安排"
    , ""
    , "- 课表角色：" <> slotName plan.slot <> "（" <> slotGloss plan.slot <> "）。" <> plan.reason
    , "- 方向：「" <> category.part <> "」部类下的「" <> category.branch <> "」。部类的范围：" <> partGloss <> "。"
    , "- 视角：" <> plan.lens <> "——" <> lensDescription <> "。"
    ]
      <> ["- 地域：" <> r <> "。这是取材的倾向；实际涉及哪些地域，在 tags 里如实填写。" | Just r <- [plan.region]]
      <> ["- 时代：" <> e <> "。" | Just e <- [plan.era]]
      <> [ "- 目标难度：" <> num plan.difficulty <> "（" <> levelDescription plan.difficulty <> "）。"
         , "- 学习者在这个方向上的估计：独立水平约 " <> num plan.actual <> "（" <> levelLabel plan.actual <> "），借助支架能达到约 " <> num plan.potential <> "（" <> levelLabel plan.potential <> "）。"
         , "  按目标难度写：低于独立水平的内容一笔带过，高于潜在水平的内容不展开。锚点与旁批就是让他从独立水平够到目标难度的支架。"
         ]
      <> topicLines
      <> threadLines
      <> [ ""
         , "## 他学过的课（不要重复，可以引用作锚点）"
         , ""
         ]
      <> (if null recent then ["（还没有学过任何一课。）"] else recent)
      <> dueLines
      <> masteredLines
      <> commentLines
      <> interestLines
      <> [ ""
         , "## 要求"
         , ""
         , "1. 检索并细读材料。时事视角先用 search_news 查最近几个月的报道；史料精读先在维基文库（site 填“文库”）或别处找到原文。"
         , "2. 按教学法写完整的一课：正文 " <> tshow env.config.lesson.minChars <> " 到 " <> tshow env.config.lesson.maxChars <> " 个汉字，分 3 到 7 节，每节附旁批。"
         , "3. 在 tags 里如实填写本课涉及的地域、时代与主题词。"
         , "4. 用 submit_lesson 交卷。"
         ]
 where
  learner = snap.learner
  category = parseCategory plan.category
  partGloss = fromMaybe "" (listToMaybe [p.gloss | p <- env.taxonomy.parts, p.name == category.part])
  lensDescription = maybe "" (.description) (findLens env.taxonomy plan.lens)
  num x = T.pack (showFFloat (Just 1) x "")

  topicLines = case plan.topicHint of
    Just topic ->
      ["- 题目已经定好：" <> topic <> maybe "" ("。" <>) plan.pitch, "  就讲这个题目。检索后若发现它站不住（查不到可靠的材料），可以在同一方向上换一个相近的题目。"]
    Nothing
      | plan.thread == Nothing ->
          [ "- 题目由你选：在这个方向与视角里选一个具体的题目。他大概率不知道，但借助本课的支架能理解，而且有“原来如此”的趣味。"
          , "  冷门度 " <> num learner.obscurity <> "（1 到 5）：" <> obscurityDescription learner.obscurity <> "。"
          ]
      | otherwise -> []

  threadLines = case plan.thread of
    Nothing -> []
    Just previousId -> case chainOf snap.lessons previousId of
      [] -> []
      chain ->
        let previous = last chain
         in [ ""
            , "## 系列：这是第 " <> tshow (length chain + 1) <> " 课（一个系列最多 " <> tshow env.config.learner.seriesMax <> " 课）"
            , ""
            , "前面各课："
            ]
              <> ["- 第 " <> tshow k <> " 课《" <> l.title <> "》：" <> l.summary | (k, l) <- zip [1 :: Int ..] chain]
              <> [ "上一课的关键概念：" <> T.intercalate "、" [c.term | c <- previous.concepts] <> "。"
                 , "上一课指出的深入方向：" <> T.intercalate "；" [n.title <> "（" <> n.why <> "）" | n <- previous.next, n.kind == "深入"] <> "。"
                 ]
              <> ["他对上一课的留言：" <> c | (_, lid, c) <- learner.comments, lid == previous.lessonId]
              <> ["这一课不要重讲前面的内容，直接从上一课的终点出发，往更深一层走；前面讲过的概念可以直接用。"]

  feedbackOf = Map.fromList [(f.lesson, f) | Event{body = EFeedback f} <- snap.events]
  recent =
    [ "- " <> tshow l.day <> "《" <> l.title <> "》（" <> l.plan.category <> "，难度 " <> num (lessonDifficulty l) <> feltNote l <> "）"
    | l <- take env.config.lesson.recentTitles (sortOn (Down . (.createdAt)) snap.lessons)
    ]
  feltNote l = case Map.lookup l.lessonId feedbackOf of
    Just f ->
      "，他觉得"
        <> (case f.felt of TooEasy -> "太容易"; JustRight -> "难度正好"; Stretch -> "吃力但跟得上"; TooHard -> "太难")
        <> (case f.known of Just Known -> "、内容早就知道"; _ -> "")
        <> (case f.liking of Love -> "、很感兴趣"; Meh -> "、不太感兴趣"; Fine -> "")
    Nothing -> ""

  dueLines = case due of
    [] -> []
    items ->
      [ ""
      , "## 该复习的内容"
      , ""
      , "下面是他学过、今天该复习的内容。如果其中有与本课自然相关的，在正文里顺带用到一两条（用一句话唤起记忆，再接着往下讲），并把用到的编号填进 recalled。不相关的不要硬凑。"
      , ""
      ]
        <> ["- [" <> identifier <> "] " <> text | (identifier, text) <- items]

  masteredLines =
    case [card | (_, state) <- masteredCards learner, Just l <- [Map.lookup state.lesson snap.lessonMap], card <- take 1 (drop state.index l.cards)] of
      [] -> []
      cards -> ["", "## 他已经牢固记住的内容（可以直接当作已知）", ""] <> ["- " <> c.front <> "：" <> c.back | c <- take 20 cards]

  commentLines = case take 8 learner.comments of
    [] -> []
    comments -> ["", "## 他最近的留言（据此调整写法）", ""] <> ["- " <> tshow d <> "：" <> c | (d, _, c) <- comments]

  interestLines =
    let scored = topicInterests learner
        liked = take 12 [t | (t, m) <- scored, m >= 0.6]
     in if null liked then [] else ["", "## 他感兴趣的主题（可用于挑选例子与类比）", "", "- " <> T.intercalate "、" liked]
