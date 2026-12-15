{- | 选题、备课与答疑用的检索工具：维基百科与维基文库（多语种）、必应新闻与读网页。

每个智能体运行有自己的 'Research'：检索与细读各有次数上限（并行调用时用原子计数器扣减），
并记下检索结果里出现过的地址、读过的地址，以及读到的正文。交卷时，参考资料的地址必须出现在
前两者之中，不能凭记忆编造；读到的正文交给审稿人，核对成稿里的说法有没有依据。
-}
module Keine.Research (
  Research,
  newResearch,
  researchTools,
  sourceProblems,
  material,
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
import Keine.Search (Hit (..), Site (..), readWiki, searchNews, searchWiki, siteHost, wikiPage)
import Keine.Text (tshow)
import Keine.Types (Source (..))
import Luwu qualified as L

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
  , notes :: IORef [(Text, Text)]
  -- ^ 读到的正文：地址与文字，新的在前。
  }

newResearch :: Http -> Int -> [Text] -> [Text] -> Int -> Int -> IO Research
newResearch http pageChars langs markets searches readLimit = do
  reader <- newReader http pageChars
  Research http reader pageChars langs markets
    <$> newIORef searches
    <*> newIORef readLimit
    <*> newIORef Map.empty
    <*> newIORef Set.empty
    <*> newIORef []

-- | 读过的全部正文，按阅读的先后，合计最多 @limit@ 个字符（每篇均分）。
material :: Research -> Int -> IO Text
material research limit = do
  pages <- reverse <$> readIORef research.notes
  let share = if null pages then limit else max 1500 (limit `div` length pages)
  pure (T.take limit (T.intercalate "\n\n" ["【" <> url <> "】\n" <> T.take share text | (url, text) <- pages]))

-- | 规范化地址：维基按“站点:语种:页面名”，其余去掉片段与末尾的斜杠。
normalizeUrl :: Text -> Text
normalizeUrl url = case wikiPage (T.replace "http://" "https://" (T.strip url)) of
  Just (site, lang, title) -> siteHost site <> ":" <> T.toLower lang <> ":" <> T.replace "_" " " title
  Nothing ->
    let noFragment = T.takeWhile (/= '#') (T.strip url)
        noScheme = fromMaybe noFragment (firstJust (T.stripPrefix "https://" noFragment) (T.stripPrefix "http://" noFragment))
        noWww = fromMaybe noScheme (T.stripPrefix "www." noScheme)
     in T.dropWhileEnd (== '/') noWww
 where
  firstJust a b = maybe b Just a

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
      <> ["参考资料里至少要有一个你用 read_wiki 或 read_page 细读过的网页" | not anyRead]

-- | 扣一次额度；用完时返回 'False'。
spend :: IORef Int -> IO Bool
spend ref = atomicModifyIORef' ref \n -> (n - 1, n > 0)

-- | 退还一次额度：读取失败（网页不存在、连不上）不该算数。
refund :: IORef Int -> IO ()
refund ref = atomicModifyIORef' ref \n -> (n + 1, ())

remember :: Research -> [Hit] -> IO ()
remember research hits = forM_ hits \hit ->
  modifyIORef' research.seen (Map.insert (normalizeUrl hit.url) hit.title)

keep :: Research -> Text -> Text -> IO ()
keep research url text = do
  modifyIORef' research.visited (Set.insert (normalizeUrl url))
  modifyIORef' research.notes ((url, text) :)

hitLines :: [Hit] -> Text
hitLines hits =
  T.unlines
    [ "- " <> h.title <> (if T.null h.media then "" else "（" <> h.media <> (if T.null h.published then "" else "，" <> h.published) <> "）") <> "\n  " <> h.url <> (if T.null h.snippet then "" else "\n  " <> T.take 200 h.snippet)
    | h <- hits
    ]

parseSite :: Maybe Text -> Site
parseSite = \case
  Just "文库" -> Wikisource
  _ -> Wikipedia

data SearchParams = SearchParams Text (Maybe Text) (Maybe Text)

instance FromJSON SearchParams where
  parseJSON = withObject "SearchParams" \o -> SearchParams <$> o .: "query" <*> o .:? "lang" <*> o .:? "site"

data NewsParams = NewsParams Text (Maybe Text)

instance FromJSON NewsParams where
  parseJSON = withObject "NewsParams" \o -> NewsParams <$> o .: "query" <*> o .:? "market"

data WikiParams = WikiParams Text Text (Maybe Text)

instance FromJSON WikiParams where
  parseJSON = withObject "WikiParams" \o -> WikiParams <$> o .: "lang" <*> o .: "title" <*> o .:? "site"

newtype PageParams = PageParams Text

instance FromJSON PageParams where
  parseJSON = withObject "PageParams" \o -> PageParams <$> o .: "url"

researchTools :: Research -> [L.SomeTool]
researchTools research =
  [ compiled searchWikiTool
  , compiled readWikiTool
  , compiled searchNewsTool
  , compiled readPageTool
  ]
 where
  exhausted what = L.errorToolResult (what <> "的次数已经用完。请根据已有的材料完成任务。")
  siteField = choice ["百科", "文库"] "百科：维基百科的条目；文库：维基文库收的原始文献（史书、条约、法条、书信等原文）。默认百科"

  searchWikiTool =
    L.agentTool
      "search_wiki"
      ("在维基百科或维基文库全文检索，返回页面名、地址与摘要。可选语种：" <> T.intercalate "、" research.langs <> "。关于某国的题目，当地语言的页面往往更详细；要引原始文献时查文库。")
      ( L.jsonParams
          ( objectOf
              [ ("query", required (stringField "检索词，用所选语种书写"))
              , ("lang", optional (choice research.langs "语种，默认 zh"))
              , ("site", optional siteField)
              ]
          )
      )
      \_ (SearchParams query lang site) _ _ -> do
        ok <- spend research.searchesLeft
        if not ok
          then pure (exhausted "检索")
          else do
            outcome <- searchWiki research.http (parseSite site) (fromMaybe "zh" lang) query
            case outcome of
              Left problem -> pure (L.errorToolResult ("检索失败：" <> problem))
              Right [] -> pure (textResult ("没有找到与「" <> query <> "」相关的页面。换个说法或换个语种试试。"))
              Right hits -> do
                remember research hits
                pure (textResult (hitLines hits))

  readWikiTool =
    L.agentTool
      "read_wiki"
      "读取维基百科条目或维基文库文献的正文（纯文本，可能被截断）。"
      ( L.jsonParams
          ( objectOf
              [ ("lang", required (choice research.langs "语种"))
              , ("title", required (stringField "页面名，与检索结果中的写法一致"))
              , ("site", optional siteField)
              ]
          )
      )
      \_ (WikiParams lang title site) _ _ -> do
        ok <- spend research.readsLeft
        if not ok
          then pure (exhausted "细读")
          else do
            let chosen = parseSite site
            outcome <- readWiki research.http research.pageChars chosen lang title
            case outcome of
              Left problem -> do
                refund research.readsLeft
                pure (L.errorToolResult ("读取失败：" <> problem))
              Right text -> do
                let url = "https://" <> lang <> "." <> siteHost chosen <> "/wiki/" <> T.replace " " "_" title
                keep research url text
                pure (textResult ("页面：" <> title <> "\n地址：" <> url <> "\n\n" <> text))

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
              Left problem -> pure (L.errorToolResult ("检索失败：" <> problem))
              Right [] -> pure (textResult ("没有找到与「" <> query <> "」相关的报道。"))
              Right hits -> do
                remember research hits
                pure (textResult (hitLines (take 12 hits)))

  readPageTool =
    L.agentTool
      "read_page"
      "读取一个网页的正文（已去掉导航等）。地址应来自检索结果；维基的地址也可以。"
      (L.jsonParams (objectOf [("url", required (stringField "网页地址"))]))
      \_ (PageParams url) _ _ -> do
        ok <- spend research.readsLeft
        if not ok
          then pure (exhausted "细读")
          else case wikiPage url of
            Just (site, lang, title) -> finish url =<< readWiki research.http research.pageChars site lang title
            Nothing -> finish url =<< readArticle research.reader url
   where
    finish url = \case
      Left problem -> do
        refund research.readsLeft
        pure (L.errorToolResult ("读取失败：" <> problem <> "。换一个来源试试。"))
      Right text -> do
        keep research url text
        pure (textResult ("地址：" <> url <> "\n字数：" <> tshow (T.length text) <> "\n\n" <> text))
