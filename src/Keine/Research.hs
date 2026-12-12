{- | 备课与答疑用的检索工具：维基百科（多语种）、必应新闻与读网页。

每个智能体运行有自己的 'Research'：检索与细读各有次数上限（并行调用时用原子计数器扣减），
并记下检索结果里出现过的地址和读过的地址。交卷时，参考资料的地址必须出现在这两者之中，
不能凭记忆编造。
-}
module Keine.Research (
  Research,
  newResearch,
  researchTools,
  sourceProblems,
  readCount,
  normalizeUrl,
) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Keine.Agent
import Keine.Article (Reader, newReader, readArticle)
import Keine.Http (Http)
import Keine.Search (Hit (..), readWikipedia, searchNews, searchWikipedia, wikipediaPage)
import Keine.Text (tshow)
import Keine.Types (Source (..))
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT

data Research = Research
  { http :: Http
  , reader :: Reader
  , pageChars :: Int
  , langs :: [Text]
  , markets :: [Text]
  , searchesLeft :: IORef Int
  , readsLeft :: IORef Int
  , seen :: IORef (Map.Map Text Text)
  -- ^ 检索结果里出现过的地址（规范化后）与标题。
  , visited :: IORef (Set.Set Text)
  -- ^ 读过的地址（规范化后）。
  }

newResearch :: Http -> Int -> [Text] -> [Text] -> Int -> Int -> IO Research
newResearch http pageChars langs markets searches readLimit = do
  reader <- newReader http pageChars
  Research http reader pageChars langs markets
    <$> newIORef searches
    <*> newIORef readLimit
    <*> newIORef Map.empty
    <*> newIORef Set.empty

readCount :: Research -> IO Int
readCount research = Set.size <$> readIORef research.visited

-- | 规范化地址：维基百科按“语种:条目名”，其余去掉片段与末尾的斜杠。
normalizeUrl :: Text -> Text
normalizeUrl url = case wikipediaPage (T.replace "http://" "https://" (T.strip url)) of
  Just (lang, title) -> "wiki:" <> T.toLower lang <> ":" <> T.replace "_" " " title
  Nothing ->
    let noFragment = T.takeWhile (/= '#') (T.strip url)
        noScheme = fromMaybe noFragment (T.stripPrefix "https://" noFragment <|> T.stripPrefix "http://" noFragment)
        noWww = fromMaybe noScheme (T.stripPrefix "www." noScheme)
     in T.dropWhileEnd (== '/') noWww
 where
  a <|> b = maybe b Just a

-- | 交卷时检查参考资料：地址必须出现在检索结果或读过的网页里，至少读过其中一个。
sourceProblems :: Research -> [Source] -> IO [Text]
sourceProblems research sources = do
  seen <- readIORef research.seen
  visited <- readIORef research.visited
  let known s = let n = normalizeUrl s.url in Map.member n seen || Set.member n visited
      unknown = [s.url | s <- sources, not (known s)]
      anyRead = any (\s -> Set.member (normalizeUrl s.url) visited) sources
  pure $
    ["参考资料的地址必须来自本次的检索结果或读过的网页，不能凭记忆写：" <> T.intercalate "、" unknown | not (null unknown)]
      <> ["参考资料里至少要有一个你用 read_wikipedia 或 read_page 细读过的网页" | not anyRead]

-- | 扣一次额度；用完时返回 'False'。
spend :: IORef Int -> IO Bool
spend ref = atomicModifyIORef' ref \n -> (n - 1, n > 0)

remember :: Research -> [Hit] -> IO ()
remember research hits = forM_ hits \hit ->
  modifyIORef' research.seen (Map.insert (normalizeUrl hit.url) hit.title)

hitLines :: [Hit] -> Text
hitLines hits =
  T.unlines
    [ "- " <> h.title <> (if T.null h.media then "" else "（" <> h.media <> (if T.null h.published then "" else "，" <> h.published) <> "）") <> "\n  " <> h.url <> (if T.null h.snippet then "" else "\n  " <> T.take 200 h.snippet)
    | h <- hits
    ]

data SearchParams = SearchParams Text (Maybe Text)

instance FromJSON SearchParams where
  parseJSON = withObject "SearchParams" \o -> SearchParams <$> o .: "query" <*> o .:? "lang"

data NewsParams = NewsParams Text (Maybe Text)

instance FromJSON NewsParams where
  parseJSON = withObject "NewsParams" \o -> NewsParams <$> o .: "query" <*> o .:? "market"

data WikiParams = WikiParams Text Text

instance FromJSON WikiParams where
  parseJSON = withObject "WikiParams" \o -> WikiParams <$> o .: "lang" <*> o .: "title"

newtype PageParams = PageParams Text

instance FromJSON PageParams where
  parseJSON = withObject "PageParams" \o -> PageParams <$> o .: "url"

researchTools :: Research -> [LT.SomeTool]
researchTools research =
  [ compiled searchWikipediaTool
  , compiled readWikipediaTool
  , compiled searchNewsTool
  , compiled readPageTool
  ]
 where
  exhausted what = LT.errorToolResult (what <> "的次数已经用完。请根据已有的材料完成任务。")

  searchWikipediaTool =
    L.agentTool
      "search_wikipedia"
      ("在维基百科全文检索，返回条目名、地址与摘要。可选语种：" <> T.intercalate "、" research.langs <> "。关于某国的题目，当地语言的维基百科往往更详细。")
      ( L.jsonParams
          ( objectOf
              [ ("query", required (stringField "检索词，用所选语种书写"))
              , ("lang", optional (choice research.langs "维基百科的语种，默认 zh"))
              ]
          )
      )
      \_ (SearchParams query lang) _ _ -> do
        ok <- spend research.searchesLeft
        if not ok
          then pure (exhausted "检索")
          else do
            let lang' = fromMaybe "zh" lang
            outcome <- searchWikipedia research.http lang' query
            case outcome of
              Left problem -> pure (LT.errorToolResult ("检索失败：" <> problem))
              Right [] -> pure (textResult ("没有找到与「" <> query <> "」相关的条目。换个说法或换个语种试试。"))
              Right hits -> do
                remember research hits
                pure (textResult (hitLines hits))

  readWikipediaTool =
    L.agentTool
      "read_wikipedia"
      "读取一个维基百科条目的正文（纯文本，可能被截断）。"
      ( L.jsonParams
          ( objectOf
              [ ("lang", required (choice research.langs "语种"))
              , ("title", required (stringField "条目名，与检索结果中的写法一致"))
              ]
          )
      )
      \_ (WikiParams lang title) _ _ -> do
        ok <- spend research.readsLeft
        if not ok
          then pure (exhausted "细读")
          else do
            outcome <- readWikipedia research.http research.pageChars lang title
            case outcome of
              Left problem -> pure (LT.errorToolResult ("读取失败：" <> problem))
              Right text -> do
                let url = "https://" <> lang <> ".wikipedia.org/wiki/" <> T.replace " " "_" title
                modifyIORef' research.visited (Set.insert (normalizeUrl url))
                pure (textResult ("条目：" <> title <> "\n地址：" <> url <> "\n\n" <> text))

  searchNewsTool =
    L.agentTool
      "search_news"
      ("用必应新闻检索最近的报道，返回标题、媒体、日期、地址与摘要。适合时事、政坛与学界的新近动态。可选地区：" <> T.intercalate "、" research.markets <> "。")
      ( L.jsonParams
          ( objectOf
              [ ("query", required (stringField "检索词，用该地区的语言书写"))
              , ("market", optional (choice research.markets "地区与语言，默认 zh-CN"))
              ]
          )
      )
      \_ (NewsParams query market) _ _ -> do
        ok <- spend research.searchesLeft
        if not ok
          then pure (exhausted "检索")
          else do
            outcome <- searchNews research.http (fromMaybe "zh-CN" market) query
            case outcome of
              Left problem -> pure (LT.errorToolResult ("检索失败：" <> problem))
              Right [] -> pure (textResult ("没有找到与「" <> query <> "」相关的报道。"))
              Right hits -> do
                remember research hits
                pure (textResult (hitLines (take 12 hits)))

  readPageTool =
    L.agentTool
      "read_page"
      "读取一个网页的正文（已去掉导航等）。地址应来自检索结果；维基百科的地址也可以。"
      (L.jsonParams (objectOf [("url", required (stringField "网页地址"))]))
      \_ (PageParams url) _ _ -> do
        ok <- spend research.readsLeft
        if not ok
          then pure (exhausted "细读")
          else case wikipediaPage url of
            Just (lang, title) -> do
              outcome <- readWikipedia research.http research.pageChars lang title
              finish url outcome
            Nothing -> finish url =<< readArticle research.reader url
   where
    finish url = \case
      Left problem -> pure (LT.errorToolResult ("读取失败：" <> problem <> "。换一个来源试试。"))
      Right text -> do
        modifyIORef' research.visited (Set.insert (normalizeUrl url))
        pure (textResult ("地址：" <> url <> "\n字数：" <> tshow (T.length text) <> "\n\n" <> text))
