{- | 课程与反馈记录。

一课（'Lesson'）由慧音按计划（'Plan'）写成，写好后不再改动。学习者的一切反馈都是只追加的
事件（'Event'）：对一课的感受、向慧音的提问与回答、复习卡片的自评。
学习者模型（"Keine.Learner"）由课程与事件推导，删掉它也能从记录里重建。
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
  cardId,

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

{- | 一课在当天课表里的角色。

* 深入：接着学习者点过“想深入”的一课往下讲，或者回到最感兴趣的方向；
* 拓展：按兴趣的估计抽取（汤普森抽样），兴趣越明确越常被抽到，但不确定的方向也有机会；
* 探索：去学习者接触最少的部类，保证视野不被兴趣圈住。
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
  Deepen -> "沿着你想继续的方向往下走"
  Extend -> "按你的兴趣估计抽取"
  Explore -> "去你很少涉足的领域"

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
  -- ^ 学习者指定的题目（“点一课”时）。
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
  }
  deriving stock (Show, Generic)

-- | 第 @k@ 张卡片（从 0 起）的编号。
cardId :: Text -> Int -> Text
cardId lesson k = lesson <> "#" <> T.pack (show k)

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
instance ToJSON Lesson where toJSON = genericToJSON snakeOptions
instance FromJSON Lesson where parseJSON = genericParseJSON snakeOptions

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

data Recall = Forgot | Hazy | Recalled
  deriving stock (Eq, Show, Enum, Bounded, Generic)

instance ToJSON Felt where toJSON = genericToJSON snakeOptions
instance FromJSON Felt where parseJSON = genericParseJSON snakeOptions
instance ToJSON Liking where toJSON = genericToJSON snakeOptions
instance FromJSON Liking where parseJSON = genericParseJSON snakeOptions
instance ToJSON Recall where toJSON = genericToJSON snakeOptions
instance FromJSON Recall where parseJSON = genericParseJSON snakeOptions

-- | 对一课的反馈。同一课可以改，按最后一次算。
data Feedback = Feedback
  { lesson :: Text
  , felt :: Felt
  , liking :: Liking
  , wantMore :: Bool
  , comment :: Text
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
      other -> fail ("未知的记录种类：" <> show other)
    pure Event{at, body}

-- | 事件所属的课；复习卡片的编号里也带着课的编号。
eventLesson :: Event -> Text
eventLesson event = case event.body of
  EFeedback x -> x.lesson
  EAsked x -> x.lesson
  EReplied x -> x.lesson
  EReview x -> T.takeWhile (/= '#') x.card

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
