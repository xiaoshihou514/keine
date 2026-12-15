{- | 课程与反馈记录。

一课（'Lesson'）由慧音按计划（'Plan'）写成，写好后不再改动。学习者的一切反馈都是只追加的
事件（'Event'）：对一课的感受、向慧音的提问与回答、复习卡片的自评、在候选题目里的取舍、
阅读时长，以及要求把某一节讲浅或讲深。学习者模型（"Keine.Learner"）由课程与事件推导，
删掉它也能从记录里重建。

后来加的字段都是可缺省的（'Maybe'），旧的课程与记录照常读入。
-}
module Keine.Types (
  -- * 计划
  Slot (..),
  slotName,
  slotGloss,
  Plan (..),

  -- * 课程
  Lesson (..),
  Section (..),
  Concept (..),
  Warmup (..),
  Next (..),
  Card (..),
  Source (..),
  Tags (..),
  Verdict (..),
  cardId,
  lessonRegions,
  lessonEra,
  lessonTopics,
  lessonDifficulty,

  -- * 候选题目
  Candidate (..),
  Menu (..),

  -- * 事件
  Event (..),
  EventBody (..),
  Feedback (..),
  Felt (..),
  Liking (..),
  Asked (..),
  Replied (..),
  Review (..),
  Recall (..),
  Novelty (..),
  Chose (..),
  Pick (..),
  Engaged (..),
  Variant (..),
  Direction (..),
  eventLesson,
  dialogueOf,
) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import GHC.Generics (Generic)
import Keine.Json (snakeOptions)

--------------------------------------------------------------------------------
-- 计划
--------------------------------------------------------------------------------

{- | 一课在课表里的角色，由调度的结果得出（见 "Keine.Planner"）：

* 深入：系列课，接着学习者想继续的一课往下讲；
* 拓展：学习者已经表现出兴趣的方向；
* 探索：没上过、或者很久没上的方向，靠调度里的“老化”轮到。
-}
data Slot = Deepen | Extend | Explore
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Slot where
  toJSON = String . slotName

instance FromJSON Slot where
  parseJSON = withText "Slot" \case
    "深入" -> pure Deepen
    "拓展" -> pure Extend
    "探索" -> pure Explore
    other -> fail ("未知的课表角色：" <> show other)

slotName :: Slot -> Text
slotName = \case
  Deepen -> "深入"
  Extend -> "拓展"
  Explore -> "探索"

slotGloss :: Slot -> Text
slotGloss = \case
  Deepen -> "系列：接着你想继续的一课往下讲"
  Extend -> "你表现出兴趣的方向"
  Explore -> "没上过或很久没上的方向"

-- | 一课的计划：学什么方向、从什么角度、多难，以及为什么这样安排。
data Plan = Plan
  { slot :: Slot
  , category :: Text
  -- ^ “部类/分支”。
  , lens :: Text
  , difficulty :: Double
  -- ^ 目标难度，1 到 10。
  , actual :: Double
  -- ^ 安排时估计的独立水平（实际发展水平）。
  , potential :: Double
  -- ^ 安排时估计的借助支架能达到的水平（潜在发展水平）。
  , reason :: Text
  , thread :: Maybe Text
  -- ^ 接续的上一课。
  , topicHint :: Maybe Text
  -- ^ 定好的题目：来自候选菜单，或学习者“点一课”。
  , region :: Maybe Text
  -- ^ 地域。只是取材的倾向，实际涉及的地域以写课时打的标签为准。
  , era :: Maybe Text
  , pitch :: Maybe Text
  -- ^ 候选题目的一句话介绍。
  , obscurity :: Maybe Double
  -- ^ 冷门度，1 到 5：越高越要避开常见题材。
  , priority :: Maybe Int
  -- ^ 调度给出的优先级，0 到 63。
  , seriesIndex :: Maybe Int
  -- ^ 系列的第几课（从 1 起）；不属于系列时没有。
  }
  deriving stock (Show, Generic)

instance ToJSON Plan where
  toJSON = genericToJSON snakeOptions

instance FromJSON Plan where
  parseJSON = genericParseJSON snakeOptions

--------------------------------------------------------------------------------
-- 课程
--------------------------------------------------------------------------------

-- | 正文的一节。@margin@ 是写在页边的旁批：类比、提示或背景，是给读者的支架。
data Section = Section
  { heading :: Text
  , body :: Text
  , margin :: Text
  }
  deriving stock (Show, Generic)

data Concept = Concept
  { term :: Text
  , explanation :: Text
  }
  deriving stock (Show, Generic)

-- | 读正文之前先猜一猜；读完后揭晓。
data Warmup = Warmup
  { question :: Text
  , reveal :: Text
  }
  deriving stock (Show, Generic)

-- | 延伸方向：@kind@ 为“深入”或“旁通”。
data Next = Next
  { title :: Text
  , why :: Text
  , kind :: Text
  }
  deriving stock (Show, Generic)

-- | 复习卡片。
data Card = Card
  { front :: Text
  , back :: Text
  }
  deriving stock (Show, Generic)

data Source = Source
  { title :: Text
  , url :: Text
  }
  deriving stock (Show, Generic)

-- | 写课时打的标签：实际涉及的地域与时代（取自分类里的名字），以及两到五个自由的主题词。
data Tags = Tags
  { regions :: [Text]
  , era :: Maybe Text
  , topics :: [Text]
  }
  deriving stock (Show, Generic)

-- | 审稿的结论：估计的难度、指出的问题（已交还作者修改过的也记在这里），以及审了几轮。
data Verdict = Verdict
  { measured :: Double
  , notes :: [Text]
  , model :: Text
  , rounds :: Int
  }
  deriving stock (Show, Generic)

data Lesson = Lesson
  { lessonId :: Text
  -- ^ “日期-序号”，例如 @2026-12-12-1@。
  , day :: Day
  , createdAt :: UTCTime
  , plan :: Plan
  , title :: Text
  , subtitle :: Text
  , hook :: Text
  -- ^ 引子：一个反直觉的事实、谜题或故事。
  , anchor :: Text
  -- ^ 从学习者大概已经知道的东西出发。
  , warmup :: Warmup
  , sections :: [Section]
  , concepts :: [Concept]
  , summary :: Text
  , next :: [Next]
  , cards :: [Card]
  , sources :: [Source]
  , model :: Text
  , inputTokens :: Int
  , outputTokens :: Int
  , tags :: Maybe Tags
  , review :: Maybe Verdict
  , recalled :: Maybe [Text]
  -- ^ 正文里重新用到的旧卡片的编号（把复习融进新课）。
  }
  deriving stock (Show, Generic)

-- | 第 @k@ 张卡片（从 0 起）的编号。
cardId :: Text -> Int -> Text
cardId lesson k = lesson <> "#" <> T.pack (show k)

-- | 一课实际涉及的地域：有标签时用标签，否则用计划里的。
lessonRegions :: Lesson -> [Text]
lessonRegions l = case l.tags of
  Just t -> t.regions
  Nothing -> maybe [] pure l.plan.region

lessonEra :: Lesson -> Maybe Text
lessonEra l = case l.tags of
  Just t -> t.era
  Nothing -> l.plan.era

lessonTopics :: Lesson -> [Text]
lessonTopics l = maybe [] (.topics) l.tags

-- | 一课的难度：审过稿的用审稿人估计的，否则用计划的目标难度。
lessonDifficulty :: Lesson -> Double
lessonDifficulty l = maybe l.plan.difficulty (.measured) l.review

--------------------------------------------------------------------------------
-- 候选题目
--------------------------------------------------------------------------------

-- | 一个候选题目：计划加上定好的题目与一句话介绍。@used@ 表示已经据此备过课。
data Candidate = Candidate
  { candidateId :: Text
  , plan :: Plan
  , title :: Text
  , pitch :: Text
  , familiarity :: Text
  -- ^ 选题人估计的知名程度：冷门、小众或常见。
  , topics :: [Text]
  , used :: Bool
  }
  deriving stock (Show, Generic)

-- | 候选菜单：按调度的优先级排列。@chosen@ 是学习者勾选、留到下次备的候选。
data Menu = Menu
  { menuId :: Text
  , day :: Day
  , createdAt :: UTCTime
  , candidates :: [Candidate]
  , chosen :: [Text]
  , model :: Text
  }
  deriving stock (Show, Generic)

instance ToJSON Section where toJSON = genericToJSON snakeOptions
instance FromJSON Section where parseJSON = genericParseJSON snakeOptions
instance ToJSON Concept where toJSON = genericToJSON snakeOptions
instance FromJSON Concept where parseJSON = genericParseJSON snakeOptions
instance ToJSON Warmup where toJSON = genericToJSON snakeOptions
instance FromJSON Warmup where parseJSON = genericParseJSON snakeOptions
instance ToJSON Next where toJSON = genericToJSON snakeOptions
instance FromJSON Next where parseJSON = genericParseJSON snakeOptions
instance ToJSON Card where toJSON = genericToJSON snakeOptions
instance FromJSON Card where parseJSON = genericParseJSON snakeOptions
instance ToJSON Source where toJSON = genericToJSON snakeOptions
instance FromJSON Source where parseJSON = genericParseJSON snakeOptions
instance ToJSON Tags where toJSON = genericToJSON snakeOptions
instance FromJSON Tags where parseJSON = genericParseJSON snakeOptions
instance ToJSON Verdict where toJSON = genericToJSON snakeOptions
instance FromJSON Verdict where parseJSON = genericParseJSON snakeOptions
instance ToJSON Lesson where toJSON = genericToJSON snakeOptions
instance FromJSON Lesson where parseJSON = genericParseJSON snakeOptions
instance ToJSON Candidate where toJSON = genericToJSON snakeOptions
instance FromJSON Candidate where parseJSON = genericParseJSON snakeOptions
instance ToJSON Menu where toJSON = genericToJSON snakeOptions
instance FromJSON Menu where parseJSON = genericParseJSON snakeOptions

--------------------------------------------------------------------------------
-- 事件
--------------------------------------------------------------------------------

-- | 读完一课的难度感受，对应最近发展区的四个位置。
data Felt
  = TooEasy
  -- ^ 太容易：不用帮助也能懂，在已有水平之内。
  | JustRight
  -- ^ 正好：有挑战，但读得懂。
  | Stretch
  -- ^ 吃力：靠旁批与锚点才跟上，在最近发展区的上沿。
  | TooHard
  -- ^ 太难：有了帮助也没懂，超出了最近发展区。
  deriving stock (Eq, Show, Enum, Bounded, Generic)

data Liking = Love | Fine | Meh
  deriving stock (Eq, Show, Enum, Bounded, Generic)

{- | 复习的结果。前三种是学习者在复习页的自评；'Seen' 表示这张卡片的内容在新课的正文里
重新出现过（没有自评，只把下次复习往后推，不升盒）。
-}
data Recall = Forgot | Hazy | Recalled | Seen
  deriving stock (Eq, Show, Enum, Bounded, Generic)

-- | 读之前对这个题目的熟悉程度。“早就知道”与“写得太浅”是两回事：前者要换冷门的题目，后者要提高难度。
data Novelty = Fresh | Heard | Known
  deriving stock (Eq, Show, Enum, Bounded, Generic)

-- | 要求把一节重讲的方向。
data Direction = Simpler | Deeper
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Felt where toJSON = genericToJSON snakeOptions
instance FromJSON Felt where parseJSON = genericParseJSON snakeOptions
instance ToJSON Liking where toJSON = genericToJSON snakeOptions
instance FromJSON Liking where parseJSON = genericParseJSON snakeOptions
instance ToJSON Recall where toJSON = genericToJSON snakeOptions
instance FromJSON Recall where parseJSON = genericParseJSON snakeOptions
instance ToJSON Novelty where toJSON = genericToJSON snakeOptions
instance FromJSON Novelty where parseJSON = genericParseJSON snakeOptions
instance ToJSON Direction where toJSON = genericToJSON snakeOptions
instance FromJSON Direction where parseJSON = genericParseJSON snakeOptions

-- | 对一课的反馈。同一课可以改，按最后一次算。
data Feedback = Feedback
  { lesson :: Text
  , felt :: Felt
  , liking :: Liking
  , wantMore :: Bool
  , comment :: Text
  , known :: Maybe Novelty
  }
  deriving stock (Show, Generic)

data Asked = Asked
  { lesson :: Text
  , text :: Text
  }
  deriving stock (Show, Generic)

data Replied = Replied
  { lesson :: Text
  , text :: Text
  , model :: Text
  }
  deriving stock (Show, Generic)

data Review = Review
  { card :: Text
  , recall :: Recall
  }
  deriving stock (Show, Generic)

-- | 候选菜单里的一项，只留学习兴趣要用的信息，记录因此不依赖菜单文件。
data Pick = Pick
  { title :: Text
  , category :: Text
  , lens :: Text
  , region :: Maybe Text
  , era :: Maybe Text
  , topics :: [Text]
  }
  deriving stock (Show, Generic)

-- | 在一份候选菜单里的取舍：勾选了哪些、看到了但没选哪些。同一份菜单按最后一次算。
data Chose = Chose
  { menu :: Text
  , picked :: [Pick]
  , passed :: [Pick]
  }
  deriving stock (Show, Generic)

-- | 一次运行里在一课上的投入：页面停留的秒数、点开参考资料的次数。
data Engaged = Engaged
  { lesson :: Text
  , seconds :: Int
  , sourceClicks :: Int
  }
  deriving stock (Show, Generic)

-- | 应学习者的要求重讲的一节（从 1 起）。
data Variant = Variant
  { lesson :: Text
  , section :: Int
  , direction :: Direction
  , body :: Text
  , margin :: Text
  , model :: Text
  }
  deriving stock (Show, Generic)

instance ToJSON Pick where toJSON = genericToJSON snakeOptions
instance FromJSON Pick where parseJSON = genericParseJSON snakeOptions
instance ToJSON Chose where toJSON = genericToJSON snakeOptions
instance FromJSON Chose where parseJSON = genericParseJSON snakeOptions
instance ToJSON Engaged where toJSON = genericToJSON snakeOptions
instance FromJSON Engaged where parseJSON = genericParseJSON snakeOptions
instance ToJSON Variant where toJSON = genericToJSON snakeOptions
instance FromJSON Variant where parseJSON = genericParseJSON snakeOptions
instance ToJSON Feedback where toJSON = genericToJSON snakeOptions
instance FromJSON Feedback where parseJSON = genericParseJSON snakeOptions
instance ToJSON Asked where toJSON = genericToJSON snakeOptions
instance FromJSON Asked where parseJSON = genericParseJSON snakeOptions
instance ToJSON Replied where toJSON = genericToJSON snakeOptions
instance FromJSON Replied where parseJSON = genericParseJSON snakeOptions
instance ToJSON Review where toJSON = genericToJSON snakeOptions
instance FromJSON Review where parseJSON = genericParseJSON snakeOptions

data EventBody
  = EFeedback Feedback
  | EAsked Asked
  | EReplied Replied
  | EReview Review
  | EChose Chose
  | EEngaged Engaged
  | EVariant Variant
  deriving stock (Show)

-- | 一条记录：时刻加内容。写成一行 JSON，@kind@ 标明种类，其余字段与内容平铺。
data Event = Event
  { at :: UTCTime
  , body :: EventBody
  }
  deriving stock (Show)

instance ToJSON Event where
  toJSON event = case toJSON content of
    Object fields -> Object (KeyMap.insert "kind" (String kind) (KeyMap.insert "at" (toJSON event.at) fields))
    other -> other
   where
    (kind, content) = case event.body of
      EFeedback x -> ("feedback", toJSON x)
      EAsked x -> ("asked", toJSON x)
      EReplied x -> ("replied", toJSON x)
      EReview x -> ("review", toJSON x)
      EChose x -> ("chose", toJSON x)
      EEngaged x -> ("engaged", toJSON x)
      EVariant x -> ("variant", toJSON x)

instance FromJSON Event where
  parseJSON = withObject "Event" \o -> do
    at <- o .: "at"
    kind <- o .: "kind"
    let value = Object o
    body <- case kind :: Text of
      "feedback" -> EFeedback <$> parseJSON value
      "asked" -> EAsked <$> parseJSON value
      "replied" -> EReplied <$> parseJSON value
      "review" -> EReview <$> parseJSON value
      "chose" -> EChose <$> parseJSON value
      "engaged" -> EEngaged <$> parseJSON value
      "variant" -> EVariant <$> parseJSON value
      other -> fail ("未知的记录种类：" <> show other)
    pure Event{at, body}

-- | 事件所属的课；复习卡片的编号里也带着课的编号。在候选里的取舍不属于哪一课。
eventLesson :: Event -> Text
eventLesson event = case event.body of
  EFeedback x -> x.lesson
  EAsked x -> x.lesson
  EReplied x -> x.lesson
  EReview x -> T.takeWhile (/= '#') x.card
  EChose _ -> ""
  EEngaged x -> x.lesson
  EVariant x -> x.lesson

-- | 一课的问答，按提问的先后；回答依次填给最早的未答问题。
dialogueOf :: [Event] -> Text -> [(Text, Maybe Text)]
dialogueOf events lesson = foldl step [] [e.body | e <- events, eventLesson e == lesson]
 where
  step acc = \case
    EAsked a -> acc <> [(a.text, Nothing)]
    EReplied r -> fill r.text acc
    _ -> acc
  fill reply = \case
    [] -> []
    (q, Nothing) : rest -> (q, Just reply) : rest
    x : rest -> x : fill reply rest
