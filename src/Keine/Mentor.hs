{- | 慧音作为“更有经验的他人”当场回应学习者：回答对一课的追问，或者应要求把某一节讲浅一点、
讲深一点。写好的旁批是固定的支架；这里的回应才是按需给的：先看清他卡在哪一步，再给出恰好够用的
解释。要求重讲的方向同时是这一课难度的证据（见 "Keine.Learner"）。
-}
module Keine.Mentor (
  replyQuestion,
  rewriteSection,
) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Agent
import Keine.Config
import Keine.Env
import Keine.Learner (clampLevel, levelDescription)
import Keine.Research
import Keine.Store (appendEvent)
import Keine.Types
import Luwu qualified as L
import Numeric (showFFloat)

data SectionDraft = SectionDraft Text Text

instance FromJSON SectionDraft where
  parseJSON = withObject "SectionDraft" \o -> SectionDraft <$> o .: "body" <*> o .: "margin"

newtype ReplyDraft = ReplyDraft Text

instance FromJSON ReplyDraft where
  parseJSON = withObject "ReplyDraft" \o -> ReplyDraft <$> o .: "text"

mentorSystem :: Text
mentorSystem =
  T.unlines
    [ "你是上白泽慧音，这位学习者的私人老师。你按维果茨基的最近发展区理论教学：先看清他独立能做到哪一步，再给出恰好够用的支架，让他自己走完最后一步。"
    , "你的回应要具体、诚恳、简短，用简体中文，不说空话套话，不用感叹号，不吹捧。"
    ]

-- | 课文的纯文本，供答疑参考。
lessonText :: Lesson -> Text
lessonText l =
  T.unlines $
    ["《" <> l.title <> "》" <> l.subtitle, "", l.hook, "", l.anchor, ""]
      <> concat [[s.heading, s.body, "（旁批：" <> s.margin <> "）", ""] | s <- l.sections]
      <> ["关键概念：" <> T.intercalate "；" [c.term <> "：" <> c.explanation | c <- l.concepts], "总结：" <> l.summary]

-- | 回答学习者对一课的追问。@dialogue@ 是这一课此前的问答（问、答交替）。
replyQuestion :: Env -> Lesson -> [(Text, Text)] -> Text -> IO ()
replyQuestion env lesson dialogue question = do
  slot <- newIORef Nothing
  let settings = env.config.mentor
      lessonSettings = env.config.lesson
      label = "答疑·" <> lesson.lessonId
  research <- newResearch env.http lessonSettings.pageChars lessonSettings.wikipediaLangs lessonSettings.newsMarkets settings.searchBudget settings.searchBudget
  let tool =
        L.agentTool
          "submit_reply"
          "提交回答。"
          (L.jsonParams (objectOf [("text", required (stringField "回答，100 到 600 字，段落之间空一行"))]))
          \_ (ReplyDraft text) _ _ -> do
            writeIORef slot (Just text)
            pure (stopResult "已记下。")
      prompt =
        T.unlines $
          [ "## 课文"
          , ""
          , T.take 9000 (lessonText lesson)
          , ""
          ]
            <> (if null dialogue then [] else ["## 此前的问答", ""] <> concat [["问：" <> q, "答：" <> a, ""] | (q, a) <- dialogue])
            <> [ "## 学习者的新问题"
               , ""
               , question
               , ""
               , "请回答。课文里有答案的，指出在哪里并换个角度讲清楚；课文没讲到的，必要时检索核实后再答，拿不准的明说。只有问题里确实含有错误的前提时，才先指出它；不要替他假设一个误解再去纠正。最后可以反问一句，引他自己再往前想一步。用 submit_reply 提交。"
               ]
  run <- runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) label env.mentorModel mentorSystem (researchTools research <> [compiled tool]) prompt "请现在用 submit_reply 提交回答。" slot
  case run.value of
    Just text -> () <$ appendEvent env.store (EReplied Replied{lesson = lesson.lessonId, text, model = run.modelName})
    Nothing -> () <$ appendEvent env.store (EReplied Replied{lesson = lesson.lessonId, text = "（这次没能回答：" <> maybe "原因不明" id run.failure <> "。可以再问一次。）", model = run.modelName})

-- | 把第 @k@ 节（从 1 起）按要求的方向重讲一遍，记下重讲的版本。
rewriteSection :: Env -> Lesson -> Int -> Direction -> IO ()
rewriteSection env lesson k direction =
  case drop (k - 1) lesson.sections of
    [] -> pure ()
    section : _ -> do
      slot <- newIORef Nothing
      let settings = env.config.mentor
          label = "重讲·" <> lesson.lessonId <> "·" <> T.pack (show k)
          current = lessonDifficulty lesson
          target = clampLevel (current + (if direction == Simpler then -1.5 else 1.5))
          how = case direction of
            Simpler ->
              [ "他觉得这一节没跟上。请讲浅一点：目标难度约 " <> level target <> "。"
              , "先想他最可能卡在哪一步：术语没解释、推理跳了一步，还是缺一个例子。从更基本的地方讲起，多用一个具体的例子或类比，一步只走一小步；宁可少讲一点，也要讲透。"
              ]
            Deeper ->
              [ "他觉得这一节意犹未尽。请讲深一点：目标难度约 " <> level target <> "。"
              , "原文讲过的不要重复。往下再走一层：机制的细节、证据从哪里来、学界的分歧、反例或例外，或者更精确的表述。拿不准的事实不要写。"
              ]
          tool =
            L.agentTool
              "submit_section"
              "提交重讲的这一节。"
              ( L.jsonParams @SectionDraft
                  ( objectOf
                      [ ("body", required (stringField "重讲的正文，200 到 700 字，段落之间空一行"))
                      , ("margin", required (stringField "旁批：一两句话，不超过 100 字"))
                      ]
                  )
              )
              \_ draft _ _ -> do
                writeIORef slot (Just draft)
                pure (stopResult "已记下。")
          prompt =
            T.unlines $
              [ "## 课文"
              , ""
              , T.take 9000 (lessonText lesson)
              , ""
              , "## 要重讲的一节：第 " <> T.pack (show k) <> " 节「" <> section.heading <> "」"
              , ""
              ]
                <> how
                <> ["", "只重讲这一节，保持与前后各节衔接。用 submit_section 提交。"]
      run <- runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) label env.mentorModel mentorSystem [compiled tool] prompt "请现在用 submit_section 提交。" slot
      case run.value of
        Just (SectionDraft body margin) ->
          () <$ appendEvent env.store (EVariant Variant{lesson = lesson.lessonId, section = k, direction, body, margin, model = run.modelName})
        Nothing -> pure ()
 where
  level x = T.pack (showFFloat (Just 1) x "") <> "（" <> levelDescription x <> "）"
