{- | 抓网页：浏览器的 User-Agent、超时、gzip（http-client 自动解压）与字符集。

多数源是 UTF-8；声明为 GBK、Big5、EUC-KR、Shift_JIS 的页面交给系统的 iconv 转换。
-}
module Keine.Http (
  Http,
  newHttp,
  fetchText,
  fetchApi,
  fetchBytes,
  resolveUrl,
) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (SomeException, displayException, evaluate, fromException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Client
import Network.Connection (TLSSettings (..))
import Network.HTTP.Client.TLS (mkManagerSettings)
import Network.HTTP.Types (hAccept, hAcceptLanguage, hContentType, hUserAgent, statusCode)
import Network.TLS qualified as TLS
import Network.TLS.Extra.Cipher qualified as TLS
import Network.URI (parseURI, parseURIReference, relativeTo, uriToString)
import System.IO (hClose)
import System.Process

newtype Http = Http Manager

{- | tls 2.x 默认要求服务器支持扩展主密钥（EMS），不支持的老服务器（韩联社、圣保罗页报等）
握手直接失败。这里改成“允许但不要求”，与浏览器、curl 的行为一致；证书校验照常进行。
-}
newHttp :: IO Http
newHttp =
  Http
    <$> newManager
      (mkManagerSettings tlsSettings Nothing)
        { managerResponseTimeout = responseTimeoutMicro 25_000_000
        , managerConnCount = 32
        }
 where
  tlsSettings =
    TLSSettingsSimple
      { settingDisableCertificateValidation = False
      , settingDisableSession = False
      , settingUseServerName = False
      , settingClientSupported =
          TLS.defaultSupported
            { TLS.supportedCiphers = TLS.ciphersuite_default
            , TLS.supportedExtendedMainSecret = TLS.AllowEMS
            }
      }

userAgent :: BS.ByteString
userAgent = "Mozilla/5.0 (X11; Linux x86_64; rv:140.0) Gecko/20100101 Firefox/140.0"

-- | 取一个地址的文本。非 2xx 与网络错误都作为 'Left' 返回。
fetchText :: Http -> Text -> IO (Either Text Text)
fetchText http address = do
  outcome <- fetchRaw http address "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8" Nothing
  case outcome of
    Left problem -> pure (Left problem)
    Right (contentType, body) -> Right <$> decodeBody contentType body

-- | 取一个地址的原始字节（例如图片），可带 Referer；最多 @limit@ 字节以内才接受。
fetchBytes :: Http -> Text -> Maybe Text -> Int -> IO (Either Text BS.ByteString)
fetchBytes http address referer limit = do
  outcome <- fetchRaw http address "image/avif,image/webp,image/png,image/jpeg,*/*;q=0.8" referer
  pure case outcome of
    Left problem -> Left problem
    Right (_, body)
      | BS.length body > limit -> Left "文件太大"
      | otherwise -> Right body

-- | 取公开接口（维基百科等）的文本。这类接口要求说明来意的 User-Agent，浏览器的标识会被限流。
fetchApi :: Http -> Text -> IO (Either Text Text)
fetchApi http address = do
  outcome <- fetchRawAs apiAgent http address "application/json" Nothing
  case outcome of
    Left problem -> pure (Left problem)
    Right (contentType, body) -> Right <$> decodeBody contentType body
 where
  apiAgent = "keine/0.1 (personal learning assistant; https://github.com/xiaoshihou514/keine)"

fetchRaw :: Http -> Text -> BS.ByteString -> Maybe Text -> IO (Either Text (Maybe BS.ByteString, BS.ByteString))
fetchRaw = fetchRawAs userAgent

fetchRawAs :: BS.ByteString -> Http -> Text -> BS.ByteString -> Maybe Text -> IO (Either Text (Maybe BS.ByteString, BS.ByteString))
fetchRawAs agent (Http manager) address accept referer = do
  outcome <- try do
    request <- parseRequest (T.unpack address)
    let prepared =
          request
            { requestHeaders =
                [ (hUserAgent, agent)
                , (hAccept, accept)
                , (hAcceptLanguage, "zh-CN,zh;q=0.9,en;q=0.8,ja;q=0.7")
                ]
                  <> [("Referer", encodeUtf8 r) | Just r <- [referer]]
            }
    response <- httpLbs prepared manager
    let status = statusCode (responseStatus response)
        body = BL.toStrict (responseBody response)
    pure
      if status >= 200 && status < 300
        then Right (lookup hContentType (responseHeaders response), body)
        else Left ("HTTP " <> T.pack (show status))
  pure case outcome of
    Left (exception :: SomeException) -> Left (describe exception)
    Right result -> result
 where
  -- http-client 的异常会把整个请求打印出来，只留下原因。
  describe exception = case fromException exception of
    Just (HttpExceptionRequest _ content) -> T.take 200 (T.pack (show content))
    Just (InvalidUrlException _ reason) -> "地址无效：" <> T.pack reason
    Nothing -> T.take 200 (T.pack (displayException exception))

-- | 按响应头、XML 声明或 meta 标签里的字符集解码。
decodeBody :: Maybe BS.ByteString -> BS.ByteString -> IO Text
decodeBody contentType body = case charset of
  Just name | name `elem` legacy -> iconv name body
  _ -> pure (decodeUtf8With lenientDecode body)
 where
  legacy = ["gbk", "gb2312", "gb18030", "big5", "euc-kr", "shift_jis", "euc-jp", "windows-1251", "x-gbk"]
  charset = case contentType >>= charsetIn of
    Just declared -> Just declared
    Nothing -> charsetIn (BS.take 2048 body)
  charsetIn bytes =
    let lowered = BC.map toLower bytes
        (_, rest) = BS.breakSubstring "charset=" lowered
        afterEq = BS.drop 8 rest
        cleaned = BC.dropWhile (`elem` ("\"' " :: String)) afterEq
        value = BC.takeWhile (\c -> c `notElem` ("\"'; >/" :: String) && c /= '\n') cleaned
     in if BS.null rest || BS.null value then Nothing else Just (BC.unpack value)

-- | 调用 iconv 转成 UTF-8；失败时退回宽松的 UTF-8 解码。
iconv :: String -> BS.ByteString -> IO Text
iconv name body = do
  let source = if name `elem` ["gbk", "gb2312", "x-gbk"] then "gb18030" else name
  outcome <- try do
    (Just input, Just output, _, handle) <-
      createProcess (proc "iconv" ["-c", "-f", source, "-t", "utf-8"]){std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream}
    (_, converted) <- concurrently (BS.hPut input body >> hClose input) (BS.hGetContents output)
    _ <- waitForProcess handle
    evaluate (decodeUtf8With lenientDecode converted)
  pure case outcome of
    Left (_ :: SomeException) -> decodeUtf8With lenientDecode body
    Right text -> text

-- | 把页面里的链接解析成绝对地址。
resolveUrl :: Text -> Text -> Maybe Text
resolveUrl base href = do
  baseUri <- parseURI (T.unpack base)
  reference <- parseURIReference (T.unpack (T.strip (T.replace " " "%20" href)))
  pure (T.pack (uriToString id (reference `relativeTo` baseUri) ""))
