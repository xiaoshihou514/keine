{- | 知识的分类：部类、分支与视角。

分类写在 @taxonomy.toml@ 里。分支以“部类/分支”作编号，学习者模型、课程与反馈记录都用它。
-}
module Keine.Taxonomy (
  Taxonomy (..),
  Part (..),
  Lens (..),
  Category (..),
  loadTaxonomy,
  categories,
  categoryKey,
  parseCategory,
  findLens,
) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.List (find, nub)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Keine.Json (configOptions)
import Keine.Toml (decodeTomlFile)

data Part = Part
  { name :: Text
  , gloss :: Text
  , branches :: [Text]
  }
  deriving stock (Show, Generic)

instance FromJSON Part where
  parseJSON = genericParseJSON configOptions

data Lens = Lens
  { name :: Text
  , description :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON Lens where
  parseJSON = genericParseJSON configOptions

data Taxonomy = Taxonomy
  { parts :: [Part]
  , lenses :: [Lens]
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

findLens :: Taxonomy -> Text -> Maybe Lens
findLens taxonomy name = find (\l -> l.name == name) taxonomy.lenses

-- | 读入分类，并检查名字不重复、不含斜杠。
loadTaxonomy :: FilePath -> IO Taxonomy
loadTaxonomy path = do
  taxonomy <- decodeTomlFile path >>= either fail pure
  let partNames = [p.name | p <- taxonomy.parts]
      keys = map categoryKey (categories taxonomy)
      lensNames = [l.name | l <- taxonomy.lenses]
      problems =
        ["部类重名" | nub partNames /= partNames]
          <> ["分支重名：同一部类下的分支不能重名" | nub keys /= keys]
          <> ["视角重名" | nub lensNames /= lensNames]
          <> ["名字里不能有斜杠：" <> T.unpack n | n <- partNames <> concatMap (.branches) taxonomy.parts, "/" `T.isInfixOf` n]
          <> ["至少要有一个部类和一个视角" | null keys || null lensNames]
  when (not (null problems)) (fail (path <> "：" <> unwords problems))
  pure taxonomy
