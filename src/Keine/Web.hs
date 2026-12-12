{- | 网页服务。页面由 @templates/@ 里的 Mustache 模板生成，每次请求时重新读入模板，改了模板刷新即可。

表单一律用 POST 提交，处理后重定向回页面（提交后刷新不会重复提交）。批改与答疑在后台线程里进行，
页面在有未完成的任务时每隔几秒自动刷新。服务只监听配置里的地址，默认本机。
-}
module Keine.Web (serve) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, displayException, finally, try)
import Control.Monad (void)
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.Lazy.Encoding qualified as TLE
import Keine.Config
import Keine.Daily
import Keine.Env
import Keine.Log (alert, recentLines, say)
import Keine.Mentor (critiqueAnswer, replyQuestion)
import Keine.Planner (planTopic)
import Keine.Store (appendEvent, loadLesson)
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Keine.View
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Directory (doesFileExist)
import System.FilePath (takeExtension, (</>))
import Text.Mustache (PName (..), compileMustacheDir, renderMustache)
import Text.Read (readMaybe)

serve :: Env -> IO ()
serve env = do
  _ <- forkIO (scheduler env)
  let host = env.config.listenHost
      port = env.config.listenPort
  say env.logger ("网页已启动：http://" <> host <> ":" <> tshow port <> "/")
  runSettings (setHost (fromString (T.unpack host)) (setPort port defaultSettings)) (app env)

app :: Env -> Application
app env request respond = do
  outcome <- try (route env request)
  case outcome of
    Right response -> respond response
    Left (e :: SomeException) -> do
      alert env.logger ("处理 " <> decodeUtf8Lenient (rawPathInfo request) <> " 时出错：" <> T.pack (displayException e))
      respond (responseLBS status500 [(hContentType, "text/plain; charset=utf-8")] (BL.fromStrict (encodeUtf8 ("出错了：" <> T.pack (displayException e)))))

route :: Env -> Request -> IO Response
route env request = case (requestMethod request, pathInfo request) of
  ("GET", []) -> do
    c <- common "today"
    jobs <- readTVarIO env.jobs
    logLines <- if c.generating then recentLines 10 env.logger else pure []
    render "index" (indexView c env.taxonomy jobs.preparing logLines)
  ("GET", ["lesson", lid]) -> do
    c <- common "today"
    case Map.lookup lid c.snap.lessonMap of
      Nothing -> notFound
      Just lesson -> do
        jobs <- readTVarIO env.jobs
        render "lesson" (lessonView c lesson jobs.critiquing (Set.member lid jobs.replying))
  ("GET", ["review"]) -> common "review" >>= render "review" . reviewView
  ("GET", ["map"]) -> common "map" >>= render "map" . (`mapView` env.taxonomy)
  ("GET", ["archive"]) -> common "archive" >>= render "archive" . archiveView
  ("GET", ["static", file]) -> static file
  ("POST", ["lesson", lid, "feedback"]) -> withLesson lid \lesson -> do
    form <- formOf request
    case (parseEnum (field "felt" form), parseEnum (field "liking" form)) of
      (Just felt, Just liking) -> do
        _ <- appendEvent env.store (EFeedback Feedback{lesson = lesson.lessonId, felt, liking, wantMore = field "want_more" form == "on", comment = T.strip (field "comment" form)})
        redirect ("/lesson/" <> lid <> "?saved=1#feedback")
      _ -> redirect ("/lesson/" <> lid <> "#feedback")
  ("POST", ["lesson", lid, "answer"]) -> withLesson lid \lesson -> do
    form <- formOf request
    let answer = T.strip (field "answer" form)
        k = fromMaybe 0 (readMaybe (T.unpack (field "q" form)))
        hints = fromMaybe 0 (readMaybe (T.unpack (field "hints" form)))
    if T.null answer || k `notElem` map (.level) lesson.questions
      then redirect ("/lesson/" <> lid <> "#q" <> tshow k)
      else do
        _ <- appendEvent env.store (EAnswer Answer{lesson = lid, question = k, text = answer, hints})
        atomically (modifyTVar' env.jobs \j -> j{critiquing = Set.insert (lid, k) j.critiquing})
        void . forkIO $
          critiqueAnswer env lesson k answer hints
            `finally` atomically (modifyTVar' env.jobs \j -> j{critiquing = Set.delete (lid, k) j.critiquing})
        redirect ("/lesson/" <> lid <> "#q" <> tshow k)
  ("POST", ["lesson", lid, "ask"]) -> withLesson lid \lesson -> do
    form <- formOf request
    let question = T.strip (field "question" form)
    if T.null question
      then redirect ("/lesson/" <> lid <> "#ask")
      else do
        snap <- snapshot env
        let history = [(q, a) | (q, Just a) <- dialogueOf snap.events lid]
        _ <- appendEvent env.store (EAsked Asked{lesson = lid, text = question})
        atomically (modifyTVar' env.jobs \j -> j{replying = Set.insert lid j.replying})
        void . forkIO $
          replyQuestion env lesson history question
            `finally` atomically (modifyTVar' env.jobs \j -> j{replying = Set.delete lid j.replying})
        redirect ("/lesson/" <> lid <> "#ask")
  ("POST", ["review"]) -> do
    form <- formOf request
    case parseEnum (field "recall" form) of
      Just recall | not (T.null (field "card" form)) -> do
        _ <- appendEvent env.store (EReview Review{card = field "card" form, recall})
        redirect "/review"
      _ -> redirect "/review"
  ("POST", ["generate"]) -> do
    form <- formOf request
    snap <- snapshot env
    let hasToday = any (\l -> l.day == snap.day) snap.lessons
        n = if field "mode" form == "extra" || hasToday then 1 else env.config.lessonsPerDay
    plans <- planFor env snap n
    _ <- startPreparation env plans
    redirect "/"
  ("POST", ["request"]) -> do
    form <- formOf request
    snap <- snapshot env
    let key = field "category" form
        topic = T.strip (field "topic" form)
        valid = key `elem` map categoryKey (categories env.taxonomy)
    if not valid || T.null topic
      then redirect "/#request"
      else do
        _ <- startPreparation env [planTopic env.taxonomy snap.learner key (field "lens" form) topic]
        redirect "/"
  _ -> notFound
 where
  common section = do
    snap <- snapshot env
    generating <- atomically (busy env)
    pure Common{snap, section, generating}

  withLesson lid continue = loadLesson env.store lid >>= maybe notFound continue

  render name value = do
    template <- compileMustacheDir (PName name) env.config.templatesDir
    pure (responseLBS status200 [(hContentType, "text/html; charset=utf-8"), (hCacheControl, "no-store")] (TLE.encodeUtf8 (renderMustache template value)))

  notFound = do
    c <- common ""
    response <- render "message" (messageView c "没有这一页" "地址可能写错了，或者这一课已经不在了。")
    pure (mapResponseStatus (const status404) response)

  redirect location = pure (responseLBS status303 [(hLocation, encodeUtf8 location)] "")

  static file
    | T.any (`elem` ("/\\" :: String)) file || ".." `T.isInfixOf` file = notFound
    | otherwise = do
        let path = env.config.staticDir </> T.unpack file
        exists <- doesFileExist path
        if exists
          then pure (responseFile status200 [(hContentType, mime (takeExtension path)), (hCacheControl, "no-cache")] path Nothing)
          else notFound

  mime = \case
    ".css" -> "text/css; charset=utf-8"
    ".js" -> "text/javascript; charset=utf-8"
    ".svg" -> "image/svg+xml"
    ".png" -> "image/png"
    ".ico" -> "image/x-icon"
    _ -> "application/octet-stream"

formOf :: Request -> IO (Map.Map Text Text)
formOf request = do
  body <- strictRequestBody request
  pure (Map.fromList [(decodeUtf8Lenient k, decodeUtf8Lenient v) | (k, v) <- parseSimpleQuery (BL.toStrict body)])

field :: Text -> Map.Map Text Text -> Text
field key = fromMaybe "" . Map.lookup key

-- | 按构造器的名字解析枚举（表单里写的是 'show' 的结果）。
parseEnum :: (Show a, Enum a, Bounded a) => Text -> Maybe a
parseEnum text = find (\x -> tshow x == text) [minBound .. maxBound]
