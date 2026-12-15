{- | 持久化。数据目录的结构：

* @lessons/<编号>.json@：每课一个文件，写好后不再改动；
* @events.jsonl@：全部反馈记录，一行一条，只追加；
* @menu.json@：当前的候选菜单，每次出新菜单时整个替换；
* @keine.log@：运行日志。

学习者模型不保存，每次由课程与记录推导。写文件都在同一把锁里进行；课程先写到临时文件再改名，
不会留下写了一半的文件。
-}
module Keine.Store (
  Store,
  openStore,
  storeDir,
  loadLessons,
  loadLesson,
  saveLesson,
  reserveLessonId,
  appendEvent,
  loadEvents,
  loadMenu,
  saveMenu,
  modifyMenu,
) where

import Control.Concurrent.MVar
import Control.Exception (SomeException, try)
import Control.Monad (forM)
import Data.Aeson (eitherDecodeStrict, encode)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, getCurrentTime)
import Keine.Types
import System.Directory
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

data Store = Store
  { dir :: FilePath
  , lock :: MVar ()
  , reserved :: IORef (Set.Set Text)
  }

storeDir :: Store -> FilePath
storeDir = (.dir)

openStore :: FilePath -> IO Store
openStore dir = do
  createDirectoryIfMissing True (dir </> "lessons")
  Store dir <$> newMVar () <*> newIORef Set.empty

lessonPath :: Store -> Text -> FilePath
lessonPath store identifier = store.dir </> "lessons" </> (T.unpack identifier <> ".json")

-- | 全部课程，按生成时间排列。读不出的文件跳过并报告。
loadLessons :: Store -> IO [Lesson]
loadLessons store = do
  names <- listDirectory (store.dir </> "lessons")
  lessons <- forM [n | n <- names, ".json" `isSuffixOf` n] \name -> do
    bytes <- BS.readFile (store.dir </> "lessons" </> name)
    case eitherDecodeStrict bytes of
      Right lesson -> pure (Just lesson)
      Left problem -> do
        hPutStrLn stderr ("跳过读不出的课程 " <> name <> "：" <> problem)
        pure Nothing
  pure (sortOn (.createdAt) (catMaybes lessons))

loadLesson :: Store -> Text -> IO (Maybe Lesson)
loadLesson store identifier
  | T.any (`elem` ("/\\." :: String)) identifier = pure Nothing
  | otherwise = do
      outcome <- try (BS.readFile (lessonPath store identifier))
      pure case outcome of
        Left (_ :: SomeException) -> Nothing
        Right bytes -> either (const Nothing) Just (eitherDecodeStrict bytes)

saveLesson :: Store -> Lesson -> IO ()
saveLesson store lesson = withMVar store.lock \_ -> do
  let path = lessonPath store lesson.lessonId
      temporary = path <> ".tmp"
  BL.writeFile temporary (encodePretty lesson)
  renameFile temporary path
  atomicModifyIORef' store.reserved \s -> (Set.delete lesson.lessonId s, ())

{- | 为某天的一课预留编号：“日期-序号”，序号接着当天已有的课与已预留的编号往下数。
备课失败时编号作废，不会复用。
-}
reserveLessonId :: Store -> Day -> IO Text
reserveLessonId store day = withMVar store.lock \_ -> do
  names <- listDirectory (store.dir </> "lessons")
  taken <- readIORef store.reserved
  let prefix = show day <> "-"
      existing = [n | n <- names, prefix `isPrefixOf` n]
      used = Set.size (Set.filter (T.isPrefixOf (T.pack prefix)) taken) + length existing
      candidates = [T.pack (prefix <> show k) | k <- [used + 1 ..]]
      free = case [c | c <- candidates, not (Set.member c taken), (T.unpack c <> ".json") `notElem` names] of
        c : _ -> c
        [] -> T.pack (prefix <> "0")
  atomicModifyIORef' store.reserved \s -> (Set.insert free s, ())
  pure free

-- | 追加一条记录，返回带时刻的记录。
appendEvent :: Store -> EventBody -> IO Event
appendEvent store body = do
  now <- getCurrentTime
  let event = Event{at = now, body}
  withMVar store.lock \_ ->
    BS.appendFile (store.dir </> "events.jsonl") (BL.toStrict (encode event) <> "\n")
  pure event

-- | 全部记录。读不出的行跳过并报告。
loadEvents :: Store -> IO [Event]
loadEvents store = do
  let path = store.dir </> "events.jsonl"
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      bytes <- withMVar store.lock \_ -> BS.readFile path
      events <- forM (filter (not . BS.null) (BC.lines bytes)) \line ->
        case eitherDecodeStrict line of
          Right event -> pure (Just event)
          Left problem -> do
            hPutStrLn stderr ("跳过读不出的记录：" <> problem)
            pure Nothing
      pure (catMaybes events)

menuPath :: Store -> FilePath
menuPath store = store.dir </> "menu.json"

-- | 当前的候选菜单；没有或读不出时为空。
loadMenu :: Store -> IO (Maybe Menu)
loadMenu store = withMVar store.lock \_ -> readMenu store

readMenu :: Store -> IO (Maybe Menu)
readMenu store = do
  outcome <- try (BS.readFile (menuPath store))
  pure case outcome of
    Left (_ :: SomeException) -> Nothing
    Right bytes -> either (const Nothing) Just (eitherDecodeStrict bytes)

writeMenu :: Store -> Menu -> IO ()
writeMenu store menu = do
  let temporary = menuPath store <> ".tmp"
  BL.writeFile temporary (encodePretty menu)
  renameFile temporary (menuPath store)

saveMenu :: Store -> Menu -> IO ()
saveMenu store menu = withMVar store.lock \_ -> writeMenu store menu

-- | 在锁里读出菜单、修改、写回；返回修改后的菜单。
modifyMenu :: Store -> (Menu -> Menu) -> IO (Maybe Menu)
modifyMenu store change = withMVar store.lock \_ -> do
  current <- readMenu store
  case current of
    Nothing -> pure Nothing
    Just menu -> do
      let menu' = change menu
      writeMenu store menu'
      pure (Just menu')
