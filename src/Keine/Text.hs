-- | 文本的小工具：压缩空白、去掉 HTML 标签、取元素内的原始文本、汉字计数。
module Keine.Text (
  cleanText,
  htmlToText,
  elementText,
  hanCount,
  chineseRatio,
  tshow,
) where

import Data.Char (isSpace, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Text.HTML.TagSoup

-- | 把连续空白压成一个空格。
cleanText :: Text -> Text
cleanText = T.unwords . T.words

-- | 去掉 HTML 标签，只留文字。
htmlToText :: Text -> Text
htmlToText = cleanText . innerText . parseTags

-- | 某个元素内部的原始文本（含 CDATA 与转义的 HTML）。
elementText :: Text -> [Tag Text] -> Text
elementText name fields =
  case dropWhile (not . isTagOpenName name) fields of
    [] -> ""
    _ : rest -> T.concat [text | TagText text <- takeWhile (not . isTagCloseName name) rest]

-- | 汉字个数（基本区与扩展 A 区），用作中文篇幅。
hanCount :: Text -> Int
hanCount = T.length . T.filter isHan
 where
  isHan c = let n = ord c in (n >= 0x4E00 && n <= 0x9FFF) || (n >= 0x3400 && n <= 0x4DBF)

-- | 非空白字符里汉字所占的比例。
chineseRatio :: Text -> Double
chineseRatio text
  | total == 0 = 0
  | otherwise = fromIntegral (hanCount text) / fromIntegral total
 where
  total = T.length (T.filter (not . isSpace) text)

tshow :: (Show a) => a -> Text
tshow = T.pack . show
