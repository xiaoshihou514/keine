{- | 当日新闻：读隔壁 aya 出的报纸（@out/<日期>/edition.json@），取各版稿件的标题与导语，
交给选题的智能体作引子。读不到就当没有新闻，不算错误。
-}
module Keine.News (
  Headline (..),
  loadHeadlines,
) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), eitherDecodeFileStrict, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, addDays)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Keine.Config (NewsConfig (..))
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))

data Headline = Headline
  { headline :: Text
  , lead :: Text
  , region :: Text
  , importance :: Int
  }

-- | 最近一期报纸的日期与稿件，重要的在前。没有配置、目录不存在或没有够新的报纸时为空。
loadHeadlines :: NewsConfig -> Day -> IO (Maybe (Day, [Headline]))
loadHeadlines settings today = case settings.ayaOutDir of
  Nothing -> pure Nothing
  Just dir -> do
    outcome <- try (listDirectory dir)
    case outcome of
      Left (_ :: SomeException) -> pure Nothing
      Right names -> do
        let days = sortOn Down [d | name <- names, Just d <- [iso8601ParseM name], d <= today, d >= addDays (negate (fromIntegral settings.maxAgeDays)) today]
        firstEdition dir days
 where
  firstEdition _ [] = pure Nothing
  firstEdition dir (d : rest) = do
    let path = dir </> show d </> "edition.json"
    exists <- doesFileExist path
    if not exists
      then firstEdition dir rest
      else do
        decoded <- eitherDecodeFileStrict path
        case decoded >>= maybe (Left "结构不符") Right . parseMaybe edition of
          Right items | not (null items) -> pure (Just (d, take settings.maxHeadlines (sortOn (Down . (.importance)) items)))
          _ -> firstEdition dir rest

edition :: Value -> Parser [Headline]
edition = withObject "edition" \o -> do
  sections <- o .:? "sections" .!= []
  concat <$> traverse section sections
 where
  section = withObject "section" \o -> do
    articles <- o .:? "articles" .!= []
    pure (mapMaybe (parseMaybe article) articles)
  article = withObject "article" \o -> do
    headline <- o .: "headline"
    lead <- o .:? "lead" .!= ""
    region <- o .:? "region" .!= ""
    importance <- o .:? "importance" .!= 0
    pure Headline{headline, lead = T.take 120 lead, region, importance}
