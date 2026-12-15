{- | 网页的视图模型：把课程、记录与学习者模型整理成交给 Mustache 模板的 JSON。

模板只负责排版，不做判断；需要的布尔值、百分比、文字都在这里算好。正文里的段落、引文与加粗在这里
转成转义过的 HTML，模板用三重花括号原样输出。
-}
module Keine.View (
  Common (..),
  indexView,
  lessonView,
  reviewView,
  mapView,
  archiveView,
  messageView,
  richText,
  chineseDate,
) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, dayOfWeek, toGregorian)
import Keine.Config (SchedulerConfig)
import Keine.Env
import Keine.Learner
import Keine.Planner (Queues (..), buildQueues, chainOf, seriesKey)
import Keine.Scheduler (Thread (..), boosted, priMax, queueLoad, ranking)
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Numeric (showFFloat)

-- | 每页都有的信息：页眉的日期、连续天数、待复习数，以及当前的栏目。
data Common = Common
  { snap :: Snapshot
  , section :: Text
  , generating :: Bool
  }

commonFields :: Common -> [(Key.Key, Value)]
commonFields c =
  [ "date_cn" .= chineseDate c.snap.day
  , "weekday" .= weekdayName c.snap.day
  , "iso_date" .= tshow c.snap.day
  , "streak" .= daysInARow c.snap
  , "has_streak" .= (daysInARow c.snap > 0)
  , "due_count" .= length (dueCards c.snap.day c.snap.learner)
  , "has_due" .= not (null (dueCards c.snap.day c.snap.learner))
  , "generating" .= c.generating
  , "nav_today" .= (c.section == "today")
  , "nav_review" .= (c.section == "review")
  , "nav_map" .= (c.section == "map")
  , "nav_archive" .= (c.section == "archive")
  ]

page :: Common -> [(Key.Key, Value)] -> Value
page c fields = Object (KeyMap.fromList (commonFields c <> fields))

-- | 连续学习的天数：从今天（今天还没动静时从昨天）往前数，每天都有记录。
daysInARow :: Snapshot -> Int
daysInARow snap =
  let days = snap.learner.activeDays
      start = if Set.member snap.day days then snap.day else pred snap.day
   in length (takeWhile (`Set.member` days) (iterate pred start))

--------------------------------------------------------------------------------
-- 公共部件
--------------------------------------------------------------------------------

num1 :: Double -> Text
num1 x = T.pack (showFFloat (Just 1) x "")

pct :: Double -> Double
pct x = (max 1 (min 10 x) - 1) / 9 * 100

-- | 最近发展区的标尺：独立水平到潜在水平的区间，以及课程难度的刻度。
ruler :: Double -> Double -> Maybe Double -> Value
ruler actual potential difficulty =
  object
    [ "actual_pct" .= pct actual
    , "potential_pct" .= pct potential
    , "actual_right_pct" .= (100 - pct actual)
    , "band_pct" .= (pct potential - pct actual)
    , "actual_text" .= num1 actual
    , "potential_text" .= num1 potential
    , "has_mark" .= isJust difficulty
    , "mark_pct" .= maybe 0 pct difficulty
    , "mark_text" .= maybe "" num1 difficulty
    , "ticks" .= [object ["n" .= n, "pos" .= pct (fromIntegral n)] | n <- [1 .. 10 :: Int]]
    ]

-- | 段落、引文与加粗：先转义，再按行分段；以 @>@ 开头的行是引用的原始材料；@**…**@ 转成 @<strong>@。
richText :: Text -> Text
richText text = T.concat (map paragraph paragraphs)
 where
  paragraphs = filter (not . T.null) (map T.strip (T.splitOn "\n" (T.replace "\r" "" text)))
  paragraph p = case T.stripPrefix ">" p of
    Just quoted -> "<blockquote><p>" <> bold (escape (T.strip quoted)) <> "</p></blockquote>"
    Nothing -> "<p>" <> bold (escape p) <> "</p>"
  bold t = case T.splitOn "**" t of
    parts | even (length parts) -> t
    parts -> T.concat [if odd i then "<strong>" <> x <> "</strong>" else x | (i, x) <- zip [0 :: Int ..] parts]

escape :: Text -> Text
escape = T.concatMap \case
  '<' -> "&lt;"
  '>' -> "&gt;"
  '&' -> "&amp;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  c -> T.singleton c

chineseDate :: Day -> Text
chineseDate day =
  let (_, m, d) = toGregorian day
   in numeral m <> "月" <> numeral d <> "日"

numeral :: Int -> Text
numeral n
  | n <= 10 = digit n
  | n < 20 = "十" <> (if n == 10 then "" else digit (n - 10))
  | otherwise = digit (n `div` 10) <> "十" <> (if n `mod` 10 == 0 then "" else digit (n `mod` 10))
 where
  digit k = T.singleton ("〇一二三四五六七八九十" `T.index` k)

weekdayName :: Day -> Text
weekdayName day = "星期" <> T.singleton ("一二三四五六日" `T.index` (fromEnum (dayOfWeek day) - 1))

feltOptions :: [(Felt, Text, Text)]
feltOptions =
  [ (TooEasy, "太容易", "不用帮助也懂")
  , (JustRight, "正好", "有挑战，但读得懂")
  , (Stretch, "吃力", "靠旁批和锚点才跟上")
  , (TooHard, "太难", "有了帮助也没懂")
  ]

likingOptions :: [(Liking, Text)]
likingOptions = [(Love, "很感兴趣"), (Fine, "还行"), (Meh, "不太感兴趣")]

noveltyOptions :: [(Novelty, Text)]
noveltyOptions = [(Fresh, "第一次听说"), (Heard, "听说过"), (Known, "早就知道")]

feltLabel :: Felt -> Text
feltLabel f = head' [l | (x, l, _) <- feltOptions, x == f]

head' :: [Text] -> Text
head' = maybe "" id . listToMaybe

latestFeedback :: Snapshot -> Text -> Maybe Feedback
latestFeedback snap lid = listToMaybe [f | Event{body = EFeedback f} <- reverse snap.events, f.lesson == lid]

lessonCard :: Snapshot -> Lesson -> Value
lessonCard snap l =
  let category = parseCategory l.plan.category
      feedback = latestFeedback snap l.lessonId
      difficulty = lessonDifficulty l
   in object
        [ "id" .= l.lessonId
        , "title" .= l.title
        , "subtitle" .= l.subtitle
        , "slot" .= slotName l.plan.slot
        , "slot_gloss" .= slotGloss l.plan.slot
        , "part" .= category.part
        , "branch" .= category.branch
        , "lens" .= l.plan.lens
        , "place" .= placeText (lessonRegions l) (lessonEra l)
        , "has_place" .= not (T.null (placeText (lessonRegions l) (lessonEra l)))
        , "difficulty" .= num1 difficulty
        , "level_label" .= levelLabel difficulty
        , "reason" .= l.plan.reason
        , "ruler" .= ruler l.plan.actual l.plan.potential (Just difficulty)
        , "feedback_done" .= isJust feedback
        , "felt" .= maybe "" (feltLabel . (.felt)) feedback
        , "day" .= tshow l.day
        , "series_index" .= l.plan.seriesIndex
        ]

-- | “越南 · 十九世纪”这样的地域与时代。
placeText :: [Text] -> Maybe Text -> Text
placeText regions era = T.intercalate " · " (filter (not . T.null) [T.intercalate "、" regions, maybe "" id era])

--------------------------------------------------------------------------------
-- 今日
--------------------------------------------------------------------------------

indexView :: Common -> Taxonomy -> [Preparing] -> [Text] -> Maybe Menu -> Bool -> Value
indexView c taxonomy preparing logLines menu menuBusy =
  page
    c
    [ "lessons" .= map (lessonCard snap) todays
    , "has_lessons" .= not (null todays)
    , "can_generate" .= (null todays && not c.generating)
    , "preparing" .= [prepItem p | p <- preparing]
    , "has_preparing" .= not (null preparing)
    , "log_lines" .= logLines
    , "parts" .= [object ["name" .= p.name, "branches" .= [object ["key" .= categoryKey (Category p.name b), "name" .= b] | b <- p.branches]] | p <- taxonomy.parts]
    , "lenses" .= [object ["name" .= l.name, "description" .= l.description] | l <- taxonomy.lenses]
    , "earlier" .= [object ["day" .= tshow d, "date_cn" .= chineseDate d, "lessons" .= map (lessonCard snap) ls] | (d, ls) <- earlier]
    , "has_earlier" .= not (null earlier)
    , "lesson_total" .= length snap.lessons
    , "is_new" .= null snap.lessons
    , "candidates" .= map candidateItem candidates
    , "has_menu" .= not (null candidates)
    , "has_chosen" .= any (\x -> x.candidateId `elem` chosen) candidates
    , "menu_busy" .= menuBusy
    , "auto_refresh" .= (if c.generating || menuBusy then Just (15 :: Int) else Nothing)
    ]
 where
  snap = c.snap
  todays = [l | l <- snap.lessons, l.day == snap.day]
  earlier = take 3 (groupDays [l | l <- snap.lessons, l.day < snap.day])
  candidates = maybe [] (\m -> [x | x <- m.candidates, not x.used]) menu
  chosen = maybe [] (.chosen) menu
  candidateItem x =
    let category = parseCategory x.plan.category
     in object
          [ "id" .= x.candidateId
          , "title" .= x.title
          , "pitch" .= x.pitch
          , "part" .= category.part
          , "branch" .= category.branch
          , "lens" .= x.plan.lens
          , "place" .= placeText (maybe [] pure x.plan.region) x.plan.era
          , "has_place" .= (isJust x.plan.region || isJust x.plan.era)
          , "familiarity" .= x.familiarity
          , "has_familiarity" .= not (T.null x.familiarity)
          , "slot" .= slotName x.plan.slot
          , "priority" .= x.plan.priority
          , "checked" .= (x.candidateId `elem` chosen)
          ]
  prepItem p =
    let category = parseCategory p.plan.category
     in object
          [ "slot" .= slotName p.plan.slot
          , "part" .= category.part
          , "branch" .= category.branch
          , "lens" .= p.plan.lens
          , "difficulty" .= num1 p.plan.difficulty
          , "reason" .= p.plan.reason
          , "topic" .= p.plan.topicHint
          , "waiting" .= (p.status == Waiting)
          , "working" .= (p.status == Working)
          , "ready" .= isReady p.status
          , "ready_id" .= readyId p.status
          , "failed" .= isFailed p.status
          , "failure" .= failure p.status
          ]
  isReady = \case Ready _ -> True; _ -> False
  readyId = \case Ready i -> i; _ -> ""
  isFailed = \case Failed _ -> True; _ -> False
  failure = \case Failed why -> T.take 200 why; _ -> ""

groupDays :: [Lesson] -> [(Day, [Lesson])]
groupDays lessons =
  sortOn (Down . fst) (Map.toList (Map.fromListWith (flip (<>)) [(l.day, [l]) | l <- lessons]))

--------------------------------------------------------------------------------
-- 一课
--------------------------------------------------------------------------------

lessonView :: Common -> Lesson -> Bool -> Set.Set Int -> Value
lessonView c l replying rewriting =
  page
    c
    [ "lesson" .= lessonCard snap l
    , "hook_html" .= richText l.hook
    , "anchor_html" .= richText l.anchor
    , "warmup_question" .= l.warmup.question
    , "warmup_reveal_html" .= richText l.warmup.reveal
    , "sections" .= [sectionItem k s | (k, s) <- zip [1 :: Int ..] l.sections]
    , "concepts" .= [object ["term" .= x.term, "explanation" .= x.explanation] | x <- l.concepts]
    , "summary" .= l.summary
    , "next" .= [object ["title" .= n.title, "why" .= n.why, "kind" .= n.kind, "deeper" .= (n.kind == "深入")] | n <- l.next]
    , "sources" .= [object ["title" .= s.title, "url" .= s.url] | s <- l.sources]
    , "feedback" .= feedbackForm
    , "dialogue" .= dialogue
    , "has_dialogue" .= not (null dialogue)
    , "replying" .= replying
    , "auto_refresh" .= (if replying || not (Set.null rewriting) then Just (6 :: Int) else Nothing)
    , "series" .= [object ["id" .= x.lessonId, "title" .= x.title, "index" .= k, "current" .= (x.lessonId == l.lessonId)] | (k, x) <- zip [1 :: Int ..] chain]
    , "has_series" .= (length chain > 1)
    , "topics" .= lessonTopics l
    , "has_topics" .= not (null (lessonTopics l))
    , "review" .= fmap reviewItem l.review
    , "model" .= l.model
    ]
 where
  snap = c.snap
  chain = chainOf snap.lessons l.lessonId
  variants = [v | Event{body = EVariant v} <- snap.events, v.lesson == l.lessonId]
  sectionItem k s =
    let mine = [v | v <- variants, v.section == k]
     in object
          [ "index" .= k
          , "heading" .= s.heading
          , "body_html" .= richText s.body
          , "margin" .= s.margin
          , "has_margin" .= not (T.null (T.strip s.margin))
          , "pending" .= Set.member k rewriting
          , "variants"
              .= [ object
                    [ "label" .= (if v.direction == Simpler then "讲浅一点" else "讲深一点" :: Text)
                    , "simpler" .= (v.direction == Simpler)
                    , "body_html" .= richText v.body
                    , "margin" .= v.margin
                    ]
                 | v <- mine
                 ]
          ]
  reviewItem v =
    object
      [ "measured" .= num1 v.measured
      , "planned" .= num1 l.plan.difficulty
      , "differs" .= (abs (v.measured - l.plan.difficulty) >= 0.5)
      , "notes" .= v.notes
      , "has_notes" .= not (null v.notes)
      , "model" .= v.model
      , "rounds" .= v.rounds
      ]
  feedbackForm =
    let current = latestFeedback snap l.lessonId
     in object
          [ "exists" .= isJust current
          , "felt" .= [object ["value" .= tshow f, "label" .= label, "gloss" .= gloss, "checked" .= (fmap (.felt) current == Just f)] | (f, label, gloss) <- feltOptions]
          , "liking" .= [object ["value" .= tshow v, "label" .= label, "checked" .= (fmap (.liking) current == Just v)] | (v, label) <- likingOptions]
          , "novelty" .= [object ["value" .= tshow v, "label" .= label, "checked" .= ((current >>= (.known)) == Just v)] | (v, label) <- noveltyOptions]
          , "want_more" .= maybe False (.wantMore) current
          , "comment" .= maybe "" (.comment) current
          ]

  dialogue =
    [ object ["question" .= q, "answered" .= isJust r, "reply_html" .= maybe "" richText r]
    | (q, r) <- dialogueOf snap.events l.lessonId
    ]

--------------------------------------------------------------------------------
-- 复习
--------------------------------------------------------------------------------

reviewView :: Common -> Value
reviewView c =
  let due = dueCards c.snap.day c.snap.learner
      card = listToMaybe [(k, s, l, x) | (k, s) <- due, Just l <- [Map.lookup s.lesson c.snap.lessonMap], x <- take 1 (drop s.index l.cards)]
      upcoming = sortOn id [s.due | s <- Map.elems c.snap.learner.cardStates, s.due > c.snap.day]
   in page
        c
        [ "has_card" .= isJust card
        , "card"
            .= fmap
              ( \(k, s, l, x) ->
                  object
                    [ "id" .= k
                    , "front" .= x.front
                    , "back_html" .= richText x.back
                    , "lesson_id" .= l.lessonId
                    , "lesson_title" .= l.title
                    , "box" .= s.box
                    , "reviews" .= s.reviews
                    , "is_new" .= (s.reviews == 0)
                    ]
              )
              card
        , "remaining" .= max 0 (length due - 1)
        , "total_cards" .= Map.size c.snap.learner.cardStates
        , "mastered" .= length (masteredCards c.snap.learner)
        , "next_due" .= fmap chineseDate (listToMaybe upcoming)
        ]

--------------------------------------------------------------------------------
-- 认知地图
--------------------------------------------------------------------------------

mapView :: Common -> Taxonomy -> SchedulerConfig -> Value
mapView c taxonomy scheduling =
  page
    c
    [ "overall" .= ruler learner.overall.actual learner.overall.potential Nothing
    , "overall_actual" .= num1 learner.overall.actual
    , "overall_potential" .= num1 learner.overall.potential
    , "overall_label" .= levelLabel learner.overall.actual
    , "feedback_count" .= learner.feedbackCount
    , "lesson_total" .= length c.snap.lessons
    , "parts" .= map partItem taxonomy.parts
    , "lenses" .= [facetItem lensInterestOf learner.lensLikes queues.lenses x | x <- taxonomy.lenses]
    , "regions" .= [facetItem regionInterestOf learner.regionLikes queues.regions x | x <- taxonomy.regions]
    , "eras" .= [facetItem eraInterestOf learner.eraLikes queues.eras x | x <- taxonomy.eras]
    , "liked_topics" .= take 24 [t | (t, m) <- topics, m >= 0.6]
    , "disliked_topics" .= take 12 [t | (t, m) <- reverse topics, m <= 0.4]
    , "has_topics" .= not (null topics)
    , "obscurity" .= num1 learner.obscurity
    , "obscurity_note" .= obscurityDescription learner.obscurity
    , "streak_note" .= streakNote
    , "queue" .= map threadItem (take 16 (ranking queues.branches))
    , "queue_load" .= queueLoad queues.branches
    , "pri_max" .= priMax
    ]
 where
  learner = c.snap.learner
  topics = topicInterests learner
  queues = buildQueues scheduling taxonomy learner c.snap.lessons c.snap.day
  seriesTitles =
    Map.fromList
      [ (seriesKey s.root, "系列：《" <> first.title <> "》")
      | s <- learner.series
      , Just first <- [Map.lookup s.root c.snap.lessonMap]
      ]
  streakNote :: Text
  streakNote
    | learner.streak >= 2 = "连续 " <> tshow learner.streak <> " 次“太容易”，难度正在大步上调。"
    | learner.streak <= -2 = "连续 " <> tshow (negate learner.streak) <> " 次“太难”，难度正在大步下调。"
    | otherwise = ""
  threadItem (key, priority, thread) =
    object
      [ "name" .= Map.findWithDefault (T.replace "/" " / " key) key seriesTitles
      , "series" .= Map.member key seriesTitles
      , "priority" .= priority
      , "priority_pct" .= (fromIntegral priority / fromIntegral priMax * 100 :: Double)
      , "nice" .= thread.nice
      , "recent" .= num1 thread.recent
      , "idle" .= thread.idleDays
      , "boosted" .= (boosted queues.branches thread && thread.nice > 0)
      ]
  partItem p =
    let band = partBand learner p.name
        interest = partInterestOf learner p.name
        count = Map.findWithDefault 0 p.name learner.partCount
     in object
          [ "name" .= p.name
          , "gloss" .= p.gloss
          , "ruler" .= ruler band.actual band.potential Nothing
          , "measured" .= Map.member p.name learner.partEvidence
          , "interest_pct" .= round' (100 * interestMean interest)
          , "interest_known" .= Map.member p.name learner.partLikes
          , "lessons" .= count
          , "untouched" .= (count == 0)
          , "branches" .= map (branchItem p.name) p.branches
          ]
  branchItem part b =
    let key = categoryKey (Category part b)
        band = bandFor learner key
        count = Map.findWithDefault 0 key learner.lessonCount
     in object
          [ "name" .= b
          , "ruler" .= ruler band.actual band.potential Nothing
          , "measured" .= Map.member key learner.leafEvidence
          , "interest_pct" .= round' (100 * interestMean (leafInterest learner key))
          , "interest_known" .= Map.member key learner.leafLikes
          , "lessons" .= count
          , "untouched" .= (count == 0)
          , "range" .= (num1 band.actual <> "–" <> num1 band.potential)
          ]
  facetItem interestOf likes queue x =
    object
      [ "name" .= x.name
      , "description" .= x.description
      , "interest_pct" .= round' (100 * interestMean (interestOf learner x.name))
      , "interest_known" .= Map.member x.name likes
      , "priority" .= maybe 0 (\(_, p, _) -> p) (listToMaybe [t | t@(k, _, _) <- ranking queue, k == x.name])
      ]
  round' :: Double -> Int
  round' = round

--------------------------------------------------------------------------------
-- 往日
--------------------------------------------------------------------------------

archiveView :: Common -> Value
archiveView c =
  page
    c
    [ "days" .= [object ["day" .= tshow d, "date_cn" .= chineseDate d, "weekday" .= weekdayName d, "lessons" .= map (lessonCard c.snap) ls] | (d, ls) <- groupDays c.snap.lessons]
    , "has_days" .= not (null c.snap.lessons)
    ]

-- | 只有一句说明的页面，例如找不到页面。
messageView :: Common -> Text -> Text -> Value
messageView c title text = page c ["title" .= title, "text" .= text]
