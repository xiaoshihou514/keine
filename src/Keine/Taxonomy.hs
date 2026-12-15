{- | 知识的分类：部类、分支，以及视角、地域、时代三个独立的维度。

分类写在 @taxonomy.toml@ 里。分支以“部类/分支”作编号，学习者模型、课程与反馈记录都用它。
一课由“分支 × 地域 × 时代 × 视角”定位；地域与时代只用于标了 @situated@ 的部类。
-}
module Keine.Taxonomy (
  Taxonomy (..),
  Part (..),
  Facet (..),
  Category (..),
  loadTaxonomy,
  categories,
  categoryKey,
  parseCategory,
  findLens,
  isSituated,
  regionsFor,
  erasFor,
) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.List (find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Keine.Json (configOptions)
import Keine.Toml (decodeTomlFile)

data Part = Part
  { name :: Text
  , gloss :: Text
  , branches :: [Text]
  , situated :: Maybe Bool
  -- ^ 这个部类的题目通常落在某个地域、某个时代。不写即否。
  }
  deriving stock (Show, Generic)

instance FromJSON Part where
  parseJSON = genericParseJSON configOptions

-- | 一个维度（视角、地域或时代）里的一项。@era@ 只用于视角：这个视角固定落在某个时代。
data Facet = Facet
  { name :: Text
  , description :: Text
  , era :: Maybe Text
  }
  deriving stock (Show, Generic)

instance FromJSON Facet where
  parseJSON = genericParseJSON configOptions

data Taxonomy = Taxonomy
  { parts :: [Part]
  , lenses :: [Facet]
  , regions :: [Facet]
  , eras :: [Facet]
  , scope :: Maybe (Map.Map Text [Text])
  -- ^ 分支本身限定的地域：“部类/分支”到可取的地域。
  , periods :: Maybe (Map.Map Text [Text])
  -- ^ 分支本身限定的时代。
  }
  deriving stock (Show, Generic)

instance FromJSON Taxonomy where
  parseJSON = genericParseJSON configOptions

-- | 一个分支：所属部类与分支名。
data Category = Category
  { part :: Text
  , branch :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | 记录用的编号：“部类/分支”。
categoryKey :: Category -> Text
categoryKey c = c.part <> "/" <> c.branch

parseCategory :: Text -> Category
parseCategory key = let (p, rest) = T.breakOn "/" key in Category p (T.drop 1 rest)

categories :: Taxonomy -> [Category]
categories taxonomy = [Category p.name b | p <- taxonomy.parts, b <- p.branches]

findLens :: Taxonomy -> Text -> Maybe Facet
findLens taxonomy name = find (\l -> l.name == name) taxonomy.lenses

-- | 这个部类是否使用地域与时代。
isSituated :: Taxonomy -> Text -> Bool
isSituated taxonomy part = or [fromMaybe False p.situated | p <- taxonomy.parts, p.name == part]

-- | 这个分支可取的地域；不设限时为空。
regionsFor :: Taxonomy -> Text -> Maybe [Text]
regionsFor taxonomy key = taxonomy.scope >>= Map.lookup key

-- | 这个分支可取的时代；不设限时为空。
erasFor :: Taxonomy -> Text -> Maybe [Text]
erasFor taxonomy key = taxonomy.periods >>= Map.lookup key

-- | 读入分类，并检查名字不重复、不含斜杠，引用到的分支、地域与时代都存在。
loadTaxonomy :: FilePath -> IO Taxonomy
loadTaxonomy path = do
  taxonomy <- decodeTomlFile path >>= either fail pure
  let partNames = [p.name | p <- taxonomy.parts]
      keys = map categoryKey (categories taxonomy)
      names facets = [f.name | f <- facets]
      eraNames = names taxonomy.eras
      problems =
        ["部类重名" | nub partNames /= partNames]
          <> ["分支重名：同一部类下的分支不能重名" | nub keys /= keys]
          <> ["视角重名" | nub (names taxonomy.lenses) /= names taxonomy.lenses]
          <> ["地域重名" | nub (names taxonomy.regions) /= names taxonomy.regions]
          <> ["时代重名" | nub eraNames /= eraNames]
          <> ["名字里不能有斜杠：" <> T.unpack n | n <- partNames <> concatMap (.branches) taxonomy.parts, "/" `T.isInfixOf` n]
          <> ["视角「" <> T.unpack l.name <> "」指定的时代不存在：" <> T.unpack e | l <- taxonomy.lenses, Just e <- [l.era], e `notElem` eraNames]
          <> ["scope 里的分支不存在：" <> T.unpack k | k <- maybe [] Map.keys taxonomy.scope, k `notElem` keys]
          <> ["scope 里的地域不存在：" <> T.unpack r | rs <- maybe [] Map.elems taxonomy.scope, r <- rs, r `notElem` names taxonomy.regions]
          <> ["periods 里的分支不存在：" <> T.unpack k | k <- maybe [] Map.keys taxonomy.periods, k `notElem` keys]
          <> ["periods 里的时代不存在：" <> T.unpack e | es <- maybe [] Map.elems taxonomy.periods, e <- es, e `notElem` eraNames]
          <> ["至少要有一个部类和一个视角" | null keys || null taxonomy.lenses]
  when (not (null problems)) (fail (path <> "：" <> unwords problems))
  pure taxonomy
