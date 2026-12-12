{- | 慧音作为“更有经验的他人”回答学习者对一课的追问：先看清他卡在哪一步，再给出恰好够用的解释，
最后反问一句，引他自己往前想。
-}
module Keine.Mentor (replyQuestion) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Agent
import Keine.Config
import Keine.Env
import Keine.Research
import Keine.Store (appendEvent)
import Keine.Types
import Luwu qualified as L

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
