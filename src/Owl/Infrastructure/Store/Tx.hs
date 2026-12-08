{-# LANGUAGE CPP #-}

{- | Canonical Store の Tx ファイルへのアクセス（追記と読込。設計書 9.5・9.6）。

Tx は追記だけで、既存のファイルを上書き・削除しない（'appendTx'）。

書込の手順：

1. @.owl/lock/@ を作成する（ディレクトリの作成は原子的）。既にあれば 'Locked'
2. 末端 Tx の集合を読み直し、判断に使った状態の末端と一致することを確かめる（不一致なら 'Stale'）
3. Tx を @.owl/tmp/@ に書き、ディスクへ同期する
4. @tx/<年>/<月>/<Tx ID>.json@ へ名前を変える（同じボリューム内の原子的な置換）
5. ロックを解除する（例外でも必ず）

名前の変更は原子的なので、不完全な Tx ファイルは生じない。中断で残った一時ファイルは 'leftovers' で報告し、自動では削除しない。
-}
module Owl.Infrastructure.Store.Tx
    ( StoreError (..)
    , txPath
    , txFiles
    , appendTx
    , loadTxs
    , loadBook
    , leftovers
    , storeDigest
    )
where

import Control.Exception (IOException, finally, try, tryJust)
import Control.Monad (filterM, foldM, guard)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeDirectory
    )
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID


#if defined(mingw32_HOST_OS)
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.Win32.File (MoveFileFlag, flushFileBuffers, moveFileEx)
import System.Win32.Types (withHandleToHANDLE)
#else
import Control.Exception (bracket)
import System.Directory (renameFile)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)
#endif

import Owl.Domain.Book
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Shared.Id (Id (..), Kind (KTx))
import Owl.Infrastructure.Codec (decodeTx, encodeTx)


-- | 保存・読込の失敗。帳簿は変えずに中断し、利用者に復旧の方法を示す。
data StoreError
    = -- | E-STO-001：ほかの書込がロックを持っている
      Locked FilePath
    | -- | E-STO-002：判断に使った末端（期待）と、保存されている末端（実際）が異なる。分岐したままの帳簿への書込も含む（E-STO-004）
      Stale [Id 'KTx] [Id 'KTx]
    | -- | 同じ Tx のファイルが既にある（上書きしない）
      AlreadyStored FilePath
    | -- | 復号できない Tx ファイル。Git から復元する
      Corrupt FilePath String
    | StoreLineage [LineageError]
    | StoreReplay TransactionError
    | -- | ファイル操作の失敗（権限・容量など）
      StoreFailed String
    deriving stock (Eq, Show)


-- | 帳簿のルートからの相対パス。記録日時（UTC）の年月で分ける。
txPath :: TxHeader -> FilePath
txPath header =
    "tx"
        </> formatTime defaultTimeLocale "%Y" (txRecordedAt header)
        </> formatTime defaultTimeLocale "%m" (txRecordedAt header)
        </> (UUID.toString u <> ".json")
    where
        Id u = txId header


-- | 保存されている Tx ファイル（パスの順。順序の根拠には使わない）。
txFiles :: FilePath -> IO [FilePath]
txFiles root = sort <$> below (root </> "tx") (2 :: Int)
    where
        below dir depth = do
            exists <- doesDirectoryExist dir
            if not exists
                then pure []
                else do
                    entries <- map (dir </>) <$> listDirectory dir
                    if depth == 0
                        then filterM (\f -> (takeExtension f == ".json" &&) <$> doesFileExist f) entries
                        else concat <$> traverse (`below` (depth - 1)) entries


{- | 他の端末に告知する帳簿の要約（9.9.1）：Tx の数と、Tx の ID（ファイル名）の集合の SHA-256。
Tx は追記だけなので数は増える一方で、要約は置き場所や保存の順によらない。
ponytail: Manifest（9.4）ができたら、その番号と ObjectHash に置き換える。
-}
storeDigest :: FilePath -> IO (Word64, ByteString)
storeDigest root = do
    names <- sort . map takeFileName <$> txFiles root
    pure (fromIntegral (length names), SHA256.hash (TE.encodeUtf8 (T.pack (unlines names))))


-- | Tx を一つ追記する。@expected@ は判断に使った状態の末端（帳簿の最初の Tx なら空、統合 Tx なら各系列の末端）。
appendTx :: FilePath -> [Id 'KTx] -> TxHeader -> [DomainEvent] -> IO (Either StoreError FilePath)
appendTx root expected header events = guarded $ withLock root do
    stored <- loadTxs root
    case stored of
        Left e -> pure (Left e)
        Right txs
            | tips /= sort expected -> pure (Left (Stale (sort expected) tips))
            | otherwise -> do
                exists <- doesFileExist final
                if exists
                    then pure (Left (AlreadyStored final))
                    else do
                        createDirectoryIfMissing True (takeDirectory temporary)
                        LBS.writeFile temporary (encodeTx header events)
                        syncFile temporary
                        created <- missingDirectories (takeDirectory final)
                        createDirectoryIfMissing True (takeDirectory final)
                        renameDurably temporary final
                        -- 作ったフォルダの名前も、親のフォルダに永続化する
                        mapM_ (syncDirectory . takeDirectory) created
                        pure (Right final)
            where
                tips = tipsOf (map fst txs)
    where
        final = root </> txPath header
        temporary = root </> ".owl" </> "tmp" </> (UUID.toString u <> ".json")
        Id u = txId header


-- | すべての Tx ファイルを復号する。壊れたファイルがあれば、そのパスとともに拒否する。
loadTxs :: FilePath -> IO (Either StoreError [(TxHeader, [DomainEvent])])
loadTxs root = guarded do
    files <- txFiles root
    traverse decodeFile files >>= pure . sequence
    where
        -- 厳格に読む（遅延読込はファイルを開いたままにし、Windows では名前の変更・削除を妨げる）
        decodeFile path = first (Corrupt path) . decodeTx . LBS.fromStrict <$> BS.readFile path


-- | 読込・線形化・再生。分岐していても照会のために再生する（書込は 'Stale' で拒否される）。
loadBook :: FilePath -> IO (Either StoreError (Lineage, BookState))
loadBook root = do
    stored <- loadTxs root
    pure do
        txs <- stored
        lineage <- first StoreLineage (linearize (map fst txs))
        let
            eventsOf = Map.fromList [(txId h, es) | (h, es) <- txs]
            replay state h = replayTransaction h (Map.findWithDefault [] (txId h) eventsOf) state
        state <- first StoreReplay (foldM replay emptyBookState (lineageOrder lineage))
        pure (lineage, state)


-- | 中断した書込の一時ファイル（Tx としては存在しない扱い。利用者が確認して削除する）。
leftovers :: FilePath -> IO [FilePath]
leftovers root = do
    let
        dir = root </> ".owl" </> "tmp"
    exists <- doesDirectoryExist dir
    if exists then sort . map (dir </>) <$> listDirectory dir else pure []


-- * 内部


tipsOf :: [TxHeader] -> [Id 'KTx]
tipsOf headers = sort [txId h | h <- headers, txId h `Set.notMember` parents]
    where
        parents = Set.fromList (concatMap (txParents . txLink) headers)


withLock :: FilePath -> IO (Either StoreError a) -> IO (Either StoreError a)
withLock root action = do
    createDirectoryIfMissing True (root </> ".owl")
    acquired <- tryJust (guard . isAlreadyExistsError) (createDirectory lock)
    case acquired of
        Left () -> pure (Left (Locked lock))
        Right () -> action `finally` removeDirectory lock
    where
        lock = root </> ".owl" </> "lock"


-- | 環境の失敗（IO 例外）を 'StoreError' に変換する。非同期例外は捕捉しない。
guarded :: IO (Either StoreError a) -> IO (Either StoreError a)
guarded action = either (Left . StoreFailed . show) id <$> try @IOException action


-- | 書き込んだファイルをディスクへ同期する。
syncFile :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncFile path = withBinaryFile path ReadWriteMode \h -> withHandleToHANDLE h flushFileBuffers
#else
syncFile path = bracket (openFd path WriteOnly defaultFileFlags) closeFd fileSynchronise
#endif


{- | 名前を変え、その変更を電源断の後にも残るようにする。
POSIX では名前の変更は親のフォルダの項目なので、変更の後に親のフォルダを同期する。
Windows では書き込みを待つ指定（@MOVEFILE_WRITE_THROUGH@）で移す。
-}
renameDurably :: FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
renameDurably from to = moveFileEx from (Just to) moveFileWriteThrough
#else
renameDurably from to = renameFile from to >> syncDirectory (takeDirectory to)
#endif


-- | フォルダの項目（名前の作成・変更）をディスクへ同期する。Windows では 'renameDurably' が担うので何もしない。
syncDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncDirectory _ = pure ()
#else
syncDirectory dir = bracket (openFd dir ReadOnly defaultFileFlags) closeFd fileSynchronise
#endif

#if defined(mingw32_HOST_OS)
-- | @MOVEFILE_WRITE_THROUGH@（Win32 の MoveFileExW。Win32 パッケージは公開していない）。
moveFileWriteThrough :: MoveFileFlag
moveFileWriteThrough = 0x8
#endif


-- | まだないフォルダ（浅い順）。作った後に、それぞれの親を同期するために使う。
missingDirectories :: FilePath -> IO [FilePath]
missingDirectories dir = do
    exists <- doesDirectoryExist dir
    if exists || takeDirectory dir == dir
        then pure []
        else (<> [dir]) <$> missingDirectories (takeDirectory dir)
