{- | 读 TOML 配置：先用 toml-parser 解析成表，再转成 aeson 的 'Value'，复用各配置类型的
'FromJSON' 实例。日期与时间按 ISO 8601 写成字符串。
-}
module Keine.Toml (decodeTomlFile) where

import Data.Aeson (FromJSON, Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither, parseJSON)
import Data.Map.Strict qualified as Map
import Data.Scientific (fromFloatDigits)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Vector qualified as V
import Toml qualified

-- | 读取并解码一个 TOML 文件。出错时的说明带上文件名。
decodeTomlFile :: (FromJSON a) => FilePath -> IO (Either String a)
decodeTomlFile path = do
  source <- TIO.readFile path
  pure case Toml.parse source of
    Left problem -> Left (path <> "：" <> problem)
    Right table -> case parseEither parseJSON (tableValue table) of
      Left problem -> Left (path <> "：" <> problem)
      Right value -> Right value

tableValue :: Toml.Table' a -> Value
tableValue (Toml.MkTable entries) =
  Object (KeyMap.fromList [(Key.fromText key, toValue value) | (key, (_, value)) <- Map.toList entries])

toValue :: Toml.Value' a -> Value
toValue = \case
  Toml.Integer' _ n -> Number (fromInteger n)
  Toml.Double' _ x -> Number (fromFloatDigits x)
  Toml.List' _ xs -> Array (V.fromList (map toValue xs))
  Toml.Table' _ table -> tableValue table
  Toml.Bool' _ b -> Bool b
  Toml.Text' _ text -> String text
  Toml.TimeOfDay' _ t -> String (T.pack (iso8601Show t))
  Toml.ZonedTime' _ t -> String (T.pack (iso8601Show t))
  Toml.LocalTime' _ t -> String (T.pack (iso8601Show t))
  Toml.Day' _ d -> String (T.pack (iso8601Show d))
