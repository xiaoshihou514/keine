{- | 公开信息检索：必应新闻（RSS 接口，不需要密钥）与维基百科（MediaWiki 接口）。

深度报道用它查背景与各方报道。必应新闻的链接是跳转地址，这里取出其中的原文地址；
维基百科的条目用接口取纯文本，简体中文按 @zh-cn@ 转换。
-}
module Keine.Search (
  Hit (..),
  searchNews,
  searchWikipedia,
  readWikipedia,
  wikipediaPage,
  hostOf,
) where

import Keine.Text (cleanText, elementText, htmlToText)
import Keine.Http (Http, fetchApi, fetchText)
import Data.Aeson (Value (..), eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.URI (escapeURIString, isUnreserved, unEscapeString)
import Text.HTML.TagSoup

-- | 一条检索结果。
data Hit = Hit
  { title :: Text
  , url :: Text
  , media :: Text
  , snippet :: Text
  , published :: Text
  }
  deriving stock (Show)

encode :: Text -> Text
encode = T.pack . escapeURIString isUnreserved . T.unpack . TE.decodeUtf8Lenient . TE.encodeUtf8

-- | 必应新闻。@market@ 例如 @zh-CN@、@en-US@。
searchNews :: Http -> Text -> Text -> IO (Either Text [Hit])
searchNews http market query = do
  page <- fetchText http ("https://www.bing.com/news/search?format=rss&count=20&mkt=" <> market <> "&q=" <> encode query)
  pure (fmap parse page)
 where
  parse body = mapMaybe hit (partitions (isTagOpenName "item") (parseTags body))
  hit tags = do
    let link = elementText "link" tags
    target <- original link
    pure
      Hit
        { title = cleanText (elementText "title" tags)
        , url = target
        , media = cleanText (elementText "News:Source" tags)
        , snippet = T.take 240 (htmlToText (elementText "description" tags))
        , published = cleanText (elementText "pubDate" tags)
        }
  -- 跳转地址形如 …/apiclick.aspx?…&url=https%3a%2f%2f…&c=…
  original link = case T.breakOn "url=" link of
    (_, rest)
      | not (T.null rest) ->
          let encoded = T.takeWhile (/= '&') (T.drop 4 (T.replace "&amp;" "&" rest))
           in Just (T.pack (unEscapeString (T.unpack encoded)))
    _ | "http" `T.isPrefixOf` link -> Just link
    _ -> Nothing

-- | 维基百科全文检索，返回条目名、地址与摘要。
searchWikipedia :: Http -> Text -> Text -> IO (Either Text [Hit])
searchWikipedia http lang query = do
  body <- fetchApi http (api lang <> "action=query&list=search&format=json&srlimit=8&srsearch=" <> encode query)
  pure do
    text <- body
    value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
    either (Left . T.pack) Right (parseEither results value)
 where
  results = withObject "search" \o -> do
    query' <- o .: "query"
    entries <- query' .: "search"
    traverse entry (toList (entries :: [Value]))
  entry = withObject "entry" \o -> do
    title <- o .: "title"
    snippet <- o .:? "snippet"
    pure
      Hit
        { title
        , url = "https://" <> lang <> ".wikipedia.org/wiki/" <> encode (T.replace " " "_" title)
        , media = "维基百科"
        , snippet = htmlToText (fromMaybe "" snippet)
        , published = ""
        }

-- | 维基百科条目的地址拆成语种与条目名。
wikipediaPage :: Text -> Maybe (Text, Text)
wikipediaPage address = do
  rest <- T.stripPrefix "https://" address
  let (host, path) = T.breakOn "/" rest
  lang <- T.stripSuffix ".wikipedia.org" (T.replace ".m.wikipedia.org" ".wikipedia.org" host)
  title <- T.stripPrefix "/wiki/" path
  pure (lang, T.replace "_" " " (T.pack (unEscapeString (T.unpack (T.takeWhile (/= '#') title)))))

-- | 维基百科条目的纯文本，最多 @limit@ 个字符。
readWikipedia :: Http -> Int -> Text -> Text -> IO (Either Text Text)
readWikipedia http limit lang title = do
  body <- fetchApi http (api lang <> "action=query&prop=extracts&explaintext=1&redirects=1&format=json&titles=" <> encode title)
  pure do
    text <- body
    value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
    extract <- either (Left . T.pack) Right (parseEither extracts value)
    if T.null (T.strip extract) then Left "条目不存在或没有正文" else Right (T.take limit extract)
 where
  extracts = withObject "extracts" \o -> do
    query' <- o .: "query"
    pages <- query' .: "pages"
    case KeyMap.elems pages of
      Object page : _ -> fromMaybe "" <$> page .:? "extract"
      _ -> pure ""

-- | 维基百科的接口地址；中文按简体转换。
api :: Text -> Text
api lang = "https://" <> lang <> ".wikipedia.org/w/api.php?" <> (if lang == "zh" then "variant=zh-cn&" else "")

-- | 地址的主机名，去掉 @www.@。
hostOf :: Text -> Text
hostOf address =
  let afterScheme = snd (T.breakOnEnd "://" address)
      host = T.toLower (T.takeWhile (`notElem` ("/:?#" :: String)) afterScheme)
   in fromMaybe host (T.stripPrefix "www." host)
