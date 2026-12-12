{- | 慧音作为“更有经验的他人”回应学习者：批改思考题的作答，回答对一课的追问。

批改的结果（0 到 3 分）连同作答前看了几条提示，一起成为最近发展区的证据：没看提示答好，
说明独立能做到；看了提示才答好，说明借助支架能做到。批改不只打分，还给一个往前推一步的追问。
-}
module Keine.Mentor (
  critiqueAnswer,
  replyQuestion,
) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Agent
import Keine.Config
import Keine.Env
import Keine.Research
import Keine.Store (appendEvent)
import Keine.Text (tshow)
import Keine.Types
import Luwu qualified as L

data Verdict = Verdict
  { score :: Int
  , praise :: Text
  , gaps :: Text
  , nudge :: Text
  }

instance FromJSON Verdict where
  parseJSON = withObject "Verdict" \o -> Verdict <$> o .: "score" <*> o .: "praise" <*> o .: "gaps" <*> o .: "nudge"

newtype ReplyDraft = ReplyDraft Text

instance FromJSON ReplyDraft where
  parseJSON = withObject "ReplyDraft" \o -> ReplyDraft <$> o .: "text"

mentorSystem :: Text
mentorSystem =
  T.unlines
    [ "你是上白泽慧音，这位学习者的私人老师。你按维果茨基的最近发展区理论教学：先看清他独立能做到哪一步，再给出恰好够用的支架，让他自己走完最后一步。"
    , "你的回应要具体、诚恳、简短，用简体中文，不说空话套话，不用感叹号，不吹捧。"
    ]

-- | 课文的纯文本，供点评与答疑参考。
lessonText :: Lesson -> Text
lessonText l =
  T.unlines $
    ["《" <> l.title <> "》" <> l.subtitle, "", l.hook, "", l.anchor, ""]
      <> concat [[s.heading, s.body, "（旁批：" <> s.margin <> "）", ""] | s <- l.sections]
      <> ["关键概念：" <> T.intercalate "；" [c.term <> "：" <> c.explanation | c <- l.concepts], "总结：" <> l.summary]

-- | 批改第 @k@ 题的作答，记下点评。
critiqueAnswer :: Env -> Lesson -> Int -> Text -> Int -> IO ()
critiqueAnswer env lesson k answer hintsUsed =
  case [q | q <- lesson.questions, q.level == k] of
    [] -> pure ()
    question : _ -> do
      slot <- newIORef (Nothing :: Maybe Verdict)
      let settings = env.config.mentor
          label = "批改·" <> lesson.lessonId <> "·" <> tshow k
          tool =
            L.agentTool
              "submit_critique"
              "提交点评。"
              ( L.jsonParams
                  ( objectOf
                      [ ("score", required (intField "0：没答到点子上；1：抓到一部分；2：基本答对；3：答得完整，甚至超出参考答案" 0 3))
                      , ("praise", required (stringField "答得好的地方，具体指出哪一句、好在哪里；答得很差时可以写他用心的地方，一两句"))
                      , ("gaps", required (stringField "缺了什么、哪里有误，具体说明；答得完整时写可以更进一步的地方。不超过 200 字"))
                      , ("nudge", required (stringField "一个往前推一步的追问或提示：答得不好时给下一级支架，让他自己再想一次，不要直接说出全部答案；答得好时提一个更深或更远的问题"))
                      ]
                  )
              )
              \_ verdict _ _ -> do
                writeIORef slot (Just verdict)
                pure (stopResult "已记下。")
          prompt =
            T.unlines
              [ "## 课文"
              , ""
              , T.take 9000 (lessonText lesson)
              , ""
              , "## 思考题（" <> levelName k <> "：" <> levelGloss k <> "）"
              , ""
              , question.prompt
              , ""
              , "渐进提示：" <> T.intercalate " / " question.hints
              , "参考答案要点：" <> question.answer
              , ""
              , "## 学习者的作答"
              , ""
              , "作答前展开了 " <> tshow hintsUsed <> " 条提示（共 " <> tshow (length question.hints) <> " 条）。"
              , ""
              , answer
              , ""
              , "请批改，用 submit_critique 提交。打分以思考的质量为准，不以字数为准；与参考答案思路不同但言之成理的，同样给高分。"
              ]
      run <- runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) label env.mentorModel mentorSystem [compiled tool] prompt "请现在用 submit_critique 提交点评。" slot
      case run.value of
        Just v ->
          () <$ appendEvent env.store (ECritique Critique{lesson = lesson.lessonId, question = k, hints = hintsUsed, score = max 0 (min 3 v.score), praise = v.praise, gaps = v.gaps, nudge = v.nudge, model = run.modelName})
        Nothing -> pure ()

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
               , "请回答。课文里有答案的，指出在哪里并换个角度讲清楚；课文没讲到的，必要时检索核实后再答，拿不准的明说。若问题说明他有误解，先点出误解。最后可以反问一句，引他自己再往前想一步。用 submit_reply 提交。"
               ]
  run <- runAgent (runner env settings.thinkingLevel settings.maxTurns settings.timeoutMinutes) label env.mentorModel mentorSystem (researchTools research <> [compiled tool]) prompt "请现在用 submit_reply 提交回答。" slot
  case run.value of
    Just text -> () <$ appendEvent env.store (EReplied Replied{lesson = lesson.lessonId, text, model = run.modelName})
    Nothing -> () <$ appendEvent env.store (EReplied Replied{lesson = lesson.lessonId, text = "（这次没能回答：" <> maybe "原因不明" id run.failure <> "。可以再问一次。）", model = run.modelName})
