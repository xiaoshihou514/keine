-- | 读一篇报道的正文，供智能体细读。结果按地址缓存。
module Keine.Article (
  Reader,
  newReader,
  readArticle,
  extractArticle,
) where

import Keine.Text (cleanText)
import Keine.Http (Http, fetchText)
import Data.IORef
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.HTML.TagSoup

data Reader = Reader
  { http :: Http
  , cache :: IORef (Map.Map Text (Either Text Text))
  , limit :: Int
  }

-- | 正文最多保留 @limit@ 个字符。
newReader :: Http -> Int -> IO Reader
newReader http limit = do
  cache <- newIORef Map.empty
  pure Reader{http, cache, limit}

-- | 取一篇报道的标题与正文；失败时给出原因。
readArticle :: Reader -> Text -> IO (Either Text Text)
readArticle reader address = do
  cached <- Map.lookup address <$> readIORef reader.cache
  case cached of
    Just result -> pure result
    Nothing -> do
      fetched <- fetchText reader.http address
      let result = fmap (T.take reader.limit . extractArticle) fetched
      modifyIORef' reader.cache (Map.insert address result)
      pure result

{- | 抽取正文：去掉脚本、导航、页眉页脚，取段落文字。段落太少的页面（例如只有导语的
快讯）退回用 meta 描述加全部可见文字。
-}
extractArticle :: Text -> Text
extractArticle html = T.intercalate "\n\n" (filter (not . T.null) [heading, body])
 where
  tags = removeSections (canonicalizeTags (parseTags html))
  heading = maybe "" ("标题：" <>) (metaContent "og:title" `orMaybe` elementTitle)
  paragraphs = nub (filter ((>= 8) . T.length) (map cleanText (paragraphTexts tags)))
  paragraphText = T.intercalate "\n" paragraphs
  body
    | T.length paragraphText >= 300 = paragraphText
    | otherwise =
        T.intercalate "\n" (filter (not . T.null) [maybe "" id (metaContent "og:description" `orMaybe` metaContent "description"), paragraphText, cleanText (innerText tags)])
  elementTitle = case dropWhile (not . isTagOpenName "title") tags of
    _ : rest -> Just (cleanText (innerText (takeWhile (not . isTagCloseName "title") rest)))
    [] -> Nothing
  metaContent key =
    listToMaybe
      [ cleanText content
      | TagOpen "meta" attributes <- tags
      , lookup "property" attributes == Just key || lookup "name" attributes == Just key
      , Just content <- [lookup "content" attributes]
      ]
  orMaybe (Just x) _ = Just x
  orMaybe Nothing y = y

-- | 每个 @<p>@ 的文字。
paragraphTexts :: [Tag Text] -> [Text]
paragraphTexts (TagOpen "p" _ : rest) =
  let (inside, after) = break (\tag -> isTagCloseName "p" tag || isTagOpenName "p" tag) rest
   in innerText inside : paragraphTexts after
paragraphTexts (_ : rest) = paragraphTexts rest
paragraphTexts [] = []

-- | 去掉不属于正文的元素及其内容。
removeSections :: [Tag Text] -> [Tag Text]
removeSections = go
 where
  skipped = ["script", "style", "noscript", "nav", "footer", "header", "aside", "form", "svg", "iframe"]
  go (TagOpen name _ : rest)
    | name `elem` skipped = go (drop 1 (dropWhile (not . isTagCloseName name) rest))
  go (tag : rest) = tag : go rest
  go [] = []
