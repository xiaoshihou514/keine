{- | 网页。页面由 @templates/@ 里的 Mustache 模板生成，每次请求时重新读入模板，改了模板刷新即可。

这不是常驻服务：每次启动打开一个页面，页面开着时每分钟报到一次；页面关掉（不再有请求）
'idleMinutes' 分钟后，或者点了“下课”，程序就退出。还有答疑或备课在进行时等它们做完。

由定时器在登录桌面之前启动时，可以设 'waitForDesktop'：先等桌面会话起来再打开页面，
等待期间不算空闲，空闲从页面打开时才开始计时。

表单一律用 POST 提交，处理后重定向回页面（提交后刷新不会重复提交）。备课、出候选、答疑与重讲
都在后台线程里进行，页面在有未完成的任务时每隔几秒自动刷新。只监听配置里的地址，默认本机。

页面报到时带上正在读的课，据此累计每课的停留时间；连同点开参考资料的次数，下课时写进记录，
作为兴趣的旁证。
-}
module Keine.Web (serve) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (SomeException, displayException, finally, try)
import Control.Monad (forM_, join, unless, void, when)
import Data.List (isPrefixOf)
import Data.IORef
import Data.Streaming.Network (bindPortTCP, bindRandomPortTCP)
import Data.Time (diffUTCTime, getCurrentTime)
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
import Keine.Log (alert, recentLines, say, warn)
import Keine.Mentor (replyQuestion, rewriteSection)
import Keine.Planner (planTopic)
import Keine.Store (appendEvent, loadLesson, loadMenu)
import Keine.Taxonomy
import Keine.Text (tshow)
import Keine.Types
import Keine.View
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp (defaultSettings, runSettingsSocket, setHost, setPort)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Text.Read (readMaybe)
import System.FilePath (takeExtension, (</>))
import Text.Mustache (PName (..), compileMustacheDir, renderMustache)

-- | 打开页面，直到页面关掉 'idleMinutes' 分钟或点了“下课”才返回。
serve :: Env -> IO ()
serve env = do
  let host = env.config.listenHost
      preference = fromString (T.unpack host)
  (port, socket) <- case env.config.listenPort of
    0 -> bindRandomPortTCP preference
    wanted -> do
      outcome <- try (bindPortTCP wanted preference)
      case outcome of
        Right socket -> pure (wanted, socket)
        Left (e :: SomeException) -> do
          warn env.logger ("端口 " <> tshow wanted <> " 用不了（" <> T.pack (displayException e) <> "），改用空闲端口")
          bindRandomPortTCP preference
  activity <- newIORef =<< getCurrentTime
  quit <- newEmptyMVar
  let url = "http://" <> host <> ":" <> tshow port <> "/"
      settings = setHost preference (setPort port defaultSettings)
      touch application request respond = do
        writeIORef activity =<< getCurrentTime
        application request respond
  say env.logger ("页面：" <> url)
  opening <- newIORef True
  _ <- forkIO do
    openPage env url
    writeIORef activity =<< getCurrentTime
    writeIORef opening False
  race_ (runSettingsSocket settings socket (touch (app env quit))) (watch opening activity quit)
  flushEngagement
  say env.logger "下课"
 where
  -- 把这次运行里各课的停留时间与点开参考资料的次数写进记录。
  flushEngagement = do
    totals <- readTVarIO env.engagement
    forM_ (Map.toList totals) \(lesson, (seconds, sourceClicks)) ->
      when (seconds > 0 || sourceClicks > 0) (void (appendEvent env.store (EEngaged Engaged{lesson, seconds, sourceClicks})))

  -- 每十秒看一次：点了“下课”，或页面已经关了足够久、也没有进行中的任务，就结束。还在等桌面时不算空闲。
  watch opening activity quit = do
    threadDelay 10_000_000
    quitting <- not <$> isEmptyMVar quit
    waiting <- readIORef opening
    now <- getCurrentTime
    last' <- readIORef activity
    running <- atomically do
      preparing <- busy env
      jobs <- readTVar env.jobs
      pure (preparing || jobs.menuBusy || not (Set.null jobs.replying) || not (Set.null jobs.rewriting))
    let idle = not waiting && diffUTCTime now last' > fromIntegral (env.config.idleMinutes * 60)
    unless (not running && (quitting || idle)) (watch opening activity quit)

{- | 用配置的命令打开网页，网址作为最后一个参数；没有配置时只打印网址。设了 'waitForDesktop'
时先等到桌面会话起来。命令退出码不为 0 时记一条警告。
-}
openPage :: Env -> Text -> IO ()
openPage env url = do
  putStrLn ("打开 " <> T.unpack url)
  case words (T.unpack env.config.openCommand) of
    [] -> pure ()
    command : arguments -> do
      when env.config.waitForDesktop (awaitDesktop env)
      outcome <- try (readCreateProcessWithExitCode (proc command (arguments <> [T.unpack url])) "")
      case outcome of
        Left (e :: SomeException) -> warn env.logger ("打不开浏览器（" <> T.pack (displayException e) <> "），请手动打开 " <> url)
        Right (ExitSuccess, _, _) -> say env.logger "已打开页面"
        Right (ExitFailure code, _, err) ->
          warn env.logger ("打开页面的命令退出码为 " <> tshow code <> "：" <> T.take 300 (T.strip (T.pack err)) <> "。请手动打开 " <> url)

{- | 等桌面会话：systemd 用户实例的 @graphical-session.target@ 已激活，且它的环境里已有
@WAYLAND_DISPLAY@ 或 @DISPLAY@（KDE、GNOME 登录后都会导入）。每 15 秒查一次。没有 systemd 时不等。
-}
awaitDesktop :: Env -> IO ()
awaitDesktop env = do
  ready <- desktopReady
  unless ready do
    say env.logger "还没有登录桌面，等桌面会话起来再打开页面"
    let loop = do
          threadDelay 15_000_000
          ok <- desktopReady
          unless ok loop
    loop
    say env.logger "桌面会话已经起来"

desktopReady :: IO Bool
desktopReady = do
  active <- try (readProcessWithExitCode "systemctl" ["--user", "is-active", "--quiet", "graphical-session.target"] "")
  case active of
    Left (_ :: SomeException) -> pure True
    Right (ExitFailure _, _, _) -> pure False
    Right (ExitSuccess, _, _) -> do
      environment <- try (readProcessWithExitCode "systemctl" ["--user", "show-environment"] "")
      pure case environment of
        Right (ExitSuccess, out, _) -> any (\line -> "WAYLAND_DISPLAY=" `isPrefixOf` line || "DISPLAY=" `isPrefixOf` line) (lines out)
        Right _ -> True
        Left (_ :: SomeException) -> True

app :: Env -> MVar () -> Application
app env quit request respond = do
  outcome <- try (route env quit request)
  case outcome of
    Right response -> respond response
    Left (e :: SomeException) -> do
      alert env.logger ("处理 " <> decodeUtf8Lenient (rawPathInfo request) <> " 时出错：" <> T.pack (displayException e))
      respond (responseLBS status500 [(hContentType, "text/plain; charset=utf-8")] (BL.fromStrict (encodeUtf8 ("出错了：" <> T.pack (displayException e)))))

route :: Env -> MVar () -> Request -> IO Response
route env quit request = case (requestMethod request, pathInfo request) of
  ("GET", []) -> do
    c <- common "today"
    jobs <- readTVarIO env.jobs
    logLines <- if c.generating || jobs.menuBusy then recentLines 10 env.logger else pure []
    menu <- loadMenu env.store
    render "index" (indexView c env.taxonomy jobs.preparing logLines menu jobs.menuBusy)
  ("GET", ["lesson", lid]) -> do
    c <- common "today"
    case Map.lookup lid c.snap.lessonMap of
      Nothing -> notFound
      Just lesson -> do
        jobs <- readTVarIO env.jobs
        render "lesson" (lessonView c lesson (Set.member lid jobs.replying) (Set.fromList [k | (l, k) <- Set.toList jobs.rewriting, l == lid]))
  ("GET", ["review"]) -> common "review" >>= render "review" . reviewView
  ("GET", ["map"]) -> common "map" >>= \c -> render "map" (mapView c env.taxonomy env.config.scheduler)
  ("GET", ["archive"]) -> common "archive" >>= render "archive" . archiveView
  ("GET", ["static", file]) -> static file
  -- 页面报到。带着 lesson 参数时，给这一课记半分钟的停留（一次运行里每课最多记四小时）。
  ("GET", ["ping"]) -> do
    case join (lookup "lesson" (queryString request)) of
      Just raw -> atomically (modifyTVar' env.engagement (Map.insertWith (\_ (s, k) -> (min 14400 (s + 30), k)) (decodeUtf8Lenient raw) (30, 0)))
      Nothing -> pure ()
    pure (responseLBS status204 [] "")
  ("POST", ["lesson", lid, "source"]) -> do
    atomically (modifyTVar' env.engagement (Map.insertWith (\_ (s, k) -> (s, k + 1)) lid (0, 1)))
    pure (responseLBS status204 [] "")
  ("POST", ["quit"]) -> do
    c <- common ""
    response <- render "message" (messageView c "下课了" "记录都已保存，这个页面可以关掉了。下次启动时再见。")
    _ <- tryPutMVar quit ()
    pure response
  ("POST", ["lesson", lid, "feedback"]) -> withLesson lid \lesson -> do
    form <- formOf request
    case (parseEnum (field "felt" form), parseEnum (field "liking" form)) of
      (Just felt, Just liking) -> do
        _ <- appendEvent env.store (EFeedback Feedback{lesson = lesson.lessonId, felt, liking, wantMore = field "want_more" form == "on", comment = T.strip (field "comment" form), known = parseEnum (field "known" form)})
        redirect ("/lesson/" <> lid <> "?saved=1#feedback")
      _ -> redirect ("/lesson/" <> lid <> "#feedback")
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
  -- 把一节讲浅一点或讲深一点。
  ("POST", ["lesson", lid, "section", index, "rewrite"]) -> withLesson lid \lesson -> do
    form <- formOf request
    let k = fromMaybe 0 (readMaybe (T.unpack index)) :: Int
    case parseEnum (field "direction" form) of
      Just direction | k >= 1 && k <= length lesson.sections -> do
        fresh <- atomically do
          jobs <- readTVar env.jobs
          let already = Set.member (lid, k) jobs.rewriting
          unless already (writeTVar env.jobs jobs{rewriting = Set.insert (lid, k) jobs.rewriting})
          pure (not already)
        when fresh . void . forkIO $
          rewriteSection env lesson k direction
            `finally` atomically (modifyTVar' env.jobs \j -> j{rewriting = Set.delete (lid, k) j.rewriting})
        redirect ("/lesson/" <> lid <> "#s" <> tshow k)
      _ -> redirect ("/lesson/" <> lid)
  -- 今天还没有课：菜单里有候选就取（勾选的优先，否则按顺序），没有就先出一份菜单。
  ("POST", ["generate"]) -> do
    picks <- takeFromMenu env Nothing env.config.lessonsPerDay
    if null picks
      then void (refreshMenu env)
      else do
        snap <- snapshot env
        void (startPreparation env (candidatePlans snap picks))
    redirect "/"
  -- 在候选里勾选：留到下次，或者现在就备。
  ("POST", ["menu", "choose"]) -> do
    pairs <- pairsOf request
    let ids = [v | ("pick", v) <- pairs]
        now = lookup "action" pairs == Just "now"
    recordChoice env ids
    running <- atomically (busy env)
    when (now && not (null ids) && not running) do
      picks <- takeFromMenu env (Just ids) 0
      snap <- snapshot env
      void (startPreparation env (candidatePlans snap picks))
    redirect (if now then "/" else "/#menu")
  ("POST", ["menu", "refresh"]) -> do
    _ <- refreshMenu env
    redirect "/#menu"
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

-- | 表单的全部键值，保留重复的键（多选框）。
pairsOf :: Request -> IO [(Text, Text)]
pairsOf request = do
  body <- strictRequestBody request
  pure [(decodeUtf8Lenient k, decodeUtf8Lenient v) | (k, v) <- parseSimpleQuery (BL.toStrict body)]

formOf :: Request -> IO (Map.Map Text Text)
formOf request = Map.fromList <$> pairsOf request

field :: Text -> Map.Map Text Text -> Text
field key = fromMaybe "" . Map.lookup key

-- | 按构造器的名字解析枚举（表单里写的是 'show' 的结果）。
parseEnum :: (Show a, Enum a, Bounded a) => Text -> Maybe a
parseEnum text = find (\x -> tshow x == text) [minBound .. maxBound]
