-- | JSON 的公共设置。
module Keine.Json (
  fieldOptions,
  snakeOptions,
  configOptions,
  writeJson,
  readJson,
) where

import Data.Aeson (FromJSON, Options (..), ToJSON, camelTo2, defaultOptions, eitherDecodeFileStrict)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL

-- | 字段名原样作键，缺省的 'Maybe' 字段可以省略。
fieldOptions :: Options
fieldOptions = defaultOptions{omitNothingFields = True}

-- | 字段名转成下划线风格，给模型看的结构用它。
snakeOptions :: Options
snakeOptions = defaultOptions{omitNothingFields = True, fieldLabelModifier = camelTo2 '_'}

-- | 配置文件（TOML）的键用下划线风格；写错的键直接报错，不静默忽略。
configOptions :: Options
configOptions = snakeOptions{rejectUnknownFields = True}

-- | 写出缩进排版的 JSON。
writeJson :: (ToJSON a) => FilePath -> a -> IO ()
writeJson path = BL.writeFile path . encodePretty

-- | 读 JSON 文件，失败时报出文件名。
readJson :: (FromJSON a) => FilePath -> IO a
readJson path = eitherDecodeFileStrict path >>= either (fail . (("读取 " <> path <> " 失败：") <>)) pure
