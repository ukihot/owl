{-# LANGUAGE CPP #-}

{- | 帳簿ディレクトリの配置（設計書 9.1.1）と、保存の共通の手順：失敗の分類、書込の排他（9.5.1 の 1・7）、
一時ファイルを経た原子的で永続的な書込（9.5.1 の 3〜6）。

@
\<book\>/
  owl.toml                               帳簿の識別（'Infrastructure.Store.Identity'）
  store/objects/\<先頭2文字\>/\<id\>.owl     保存オブジェクト（'Infrastructure.Store.Object'）。追記のみ
  store/manifests/\<peer\>.owl             端末ごとの最新の Manifest（'Infrastructure.Store.Manifest'）
  .owl/lock/owner.json                   書込の排他と、その保持者
  .owl/tmp/                              書込の一時ファイル（中断で残れば 'leftovers'）
  .owl/state/manifest-seen.toml          各端末について最後に受け入れた Manifest の番号
  .owl/state/sync-status.json            同期のプロセスの最後の状態（'Infrastructure.Sync.Control'）
  .owl/run/                              動いている同期のプロセスのロックと停止の要求
@
-}
module Infrastructure.Store.Layout
    ( StoreError (..)
    , StoreReason (..)
    , detailReason
    , IntegrityProblem (..)
    , LockOwner (..)
    , storeDir
    , objectsDir
    , manifestsDir
    , localDir
    , lockDir
    , stateDir
    , runDir
    , guarded
    , withLock
    , unlock
    , syncFile
    , renameDurably
    , writeDurably
    , leftovers
    , readStrict
    )
where

import Control.Exception (IOException, finally, try, tryJust)
import Control.Monad (guard, (<=<))
import Data.Aeson (object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List (find, isInfixOf, isPrefixOf, sort, stripPrefix)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , listDirectory
    , removeDirectoryRecursive
    )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)
import System.Process (getCurrentPid)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS


#if defined(mingw32_HOST_OS)
import Data.Bits ((.|.))
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.Win32.File (MoveFileFlag, flushFileBuffers, moveFileEx)
import System.Win32.Types (withHandleToHANDLE)
#else
import Control.Exception (bracket)
import System.Directory (doesFileExist, renameFile)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)
#endif

import Domain.Book (LineageError, TransactionError)
import Domain.Shared.Id (Id, Kind (KTx))


-- | 保存・読込の失敗（'InfrastructureError' の一種）。帳簿は変えずに中断し、利用者に復旧の方法を示す。
data StoreError
    = -- | E-STO-001：ほかの書込がロックを持っている（保持者が読めればその情報）
      Locked FilePath (Maybe LockOwner)
    | -- | E-STO-002：判断に使った末端（期待）と、保存されている末端（実際）が異なる。分岐したままの帳簿への書込も含む（E-STO-004）
      Stale [Id 'KTx] [Id 'KTx]
    | -- | 同じ Tx ID の Tx が既にある（上書きしない）
      AlreadyStored (Id 'KTx)
    | -- | 読めない・壊れた・差し替えられたファイル（他の帳簿のオブジェクト、正規化されていない表現、新しすぎる版を含む）
      Unreadable FilePath String
    | -- | 帳簿の形式（@owl.toml@ の @book.format@）がこの OWL より新しい（DR-043）
      UnsupportedFormat FilePath Int
    | -- | 正本があるのに帳簿の識別（@owl.toml@）がない
      MissingIdentity FilePath
    | -- | 新しい帳簿を作ろうとしたフォルダに、既に帳簿（@owl.toml@ か @store/@）がある（上書きしない）
      BookExists FilePath
    | -- | 同じ Tx ID で内容（'TxDigest'）が違う Tx が二つある（9.3.4）
      Equivocation (Id 'KTx)
    | -- | 完全性の問題（9.4.2）がある帳簿には書き込まない。照会はできる
      Unhealthy [IntegrityProblem]
    | StoreLineage [LineageError]
    | StoreReplay TransactionError
    | -- | ファイル操作の失敗（権限・容量など）
      StoreFailed StoreReason
    deriving stock (Eq, Show)


{- | 保存・復元の失敗の理由。文言は持たず、種類だけを返す（文言化は Interface 層）。
外部（OS・解析器）の詳細は 'ExternalReason' にそのまま残す。
-}
data StoreReason
    = KeyStoreUnavailableReason
    | RecoveryCodeNotConfirmed
    | DivergedKeyRotationRefused
    | MigrationDestinationExists
    | MigrationEvidenceUnsupported
    | MigrationSourceCheckFailed
    | MigrationTrialMismatch
    | MigrationNoTransactions
    | MigrationMismatch
    | MigrationParentMissing
    | MigrationTxMissing
    | MigrationSymlinkFound
    | MigrationNonTxObject
    | RepositoryMismatch
    | InvalidKeyMaterial
    | DecryptionFailed
    | SignatureMismatch
    | KeyNotRegistered
    | RecoveryPackageInvalid
    | RecoveryPackageSignatureInvalid
    | DifferentKeyRegistered
    | NewPeerIdRequired
    | RootKeyMismatch
    | DataKeyMismatch
    | RecoveryWordListMissing String
    | RecoveryWordListInvalid
    | RecoveryCodeMalformed
    | BackupManifestMissing
    | BackupSealedInvalid
    | BackupCatalogSignatureMismatch
    | StoredObjectInvalid
    | ExternalReason String
    deriving stock (Eq, Show)


{- | 下位層（暗号・復旧・解析器）が文字列で返した理由を種類に分類する。
既知の理由は構成子にし、未知の詳細（OS や解析器の文）はそのまま残す。
-}
detailReason :: String -> StoreReason
detailReason detail
    | "E-CRY-001" `isPrefixOf` detail = KeyStoreUnavailableReason
    | Just places <- wordListPlaces detail = RecoveryWordListMissing places
    | otherwise = maybe (ExternalReason detail) snd (find ((`isInfixOf` detail) . fst) known)
    where
        wordListPlaces s = do
            rest <- stripPrefix "復旧コードの語彙ファイル（data/bip39-english.txt）が見つかりません。探した場所: " s
            pure (takeWhile (/= '。') rest)
        known =
            [ ("復旧コードの語彙ファイルが不正", RecoveryWordListInvalid)
            , ("復旧コードは英小文字の 24 語", RecoveryCodeMalformed)
            , ("バックアップ目録の署名が一致しません", BackupCatalogSignatureMismatch)
            , ("バックアップの暗号化区画が不正", BackupSealedInvalid)
            , ("復旧パッケージの署名が不正", RecoveryPackageSignatureInvalid)
            , ("復旧パッケージの形式", RecoveryPackageInvalid)
            , ("復旧元の端末 ID が不正", RecoveryPackageInvalid)
            , ("既に異なる鍵が登録されている", DifferentKeyRegistered)
            , ("復旧には新しい端末 ID が必要", NewPeerIdRequired)
            , ("Organization Root 鍵が復旧パッケージと違う", RootKeyMismatch)
            , ("データ鍵が復旧パッケージと違う", DataKeyMismatch)
            , ("帳簿の鍵がこの端末に登録されていない", KeyNotRegistered)
            , ("暗号文の認証に失敗", DecryptionFailed)
            , ("本文の署名が一致しない", SignatureMismatch)
            , ("移行元にシンボリックリンクがあります", MigrationSymlinkFound)
            , ("移行先に Tx 以外のオブジェクトがあります", MigrationNonTxObject)
            , ("鍵・nonce・署名の形式が不正", InvalidKeyMaterial)
            , ("鍵交換の公開鍵が不正", InvalidKeyMaterial)
            , ("包装する鍵の長さが不正", InvalidKeyMaterial)
            , ("包装された鍵の長さが不正", InvalidKeyMaterial)
            , ("復旧コードまたは salt の形式が不正", InvalidKeyMaterial)
            , ("登録された公開鍵が不正", InvalidKeyMaterial)
            , ("署名鍵が不正", InvalidKeyMaterial)
            , ("鍵の形式が不正", InvalidKeyMaterial)
            , ("Envelope", StoredObjectInvalid)
            , ("非正規", StoredObjectInvalid)
            , ("未知の鍵の種類", StoredObjectInvalid)
            , ("鍵の版が不正", StoredObjectInvalid)
            , ("鍵の版が多すぎる", StoredObjectInvalid)
            , ("Epoch が不正", StoredObjectInvalid)
            , ("帳簿またはオブジェクトの ID が違う", StoredObjectInvalid)
            , ("署名者または署名方式が不正", StoredObjectInvalid)
            ]


-- | 目録の照合（9.4.2、CHK-INT-04）で見つかった Error。照会は続けられるが、更新は拒否する。
data IntegrityProblem
    = -- | Manifest の末端の Tx がない
      TipMissing (Id 'KTx)
    | -- | Manifest の末端の Tx の 'TxDigest' が違う（差し替え）
      TipDigestMismatch (Id 'KTx)
    | -- | 末端から到達できる Tx の数が Manifest の @txCount@ と違う（途中の Tx の欠落）：Manifest の値・実際
      CountMismatch Int Int
    | -- | 子が参照する親の 'TxDigest' が、保存されている親と違う（差し替え）：子・親
      ParentDigestMismatch (Id 'KTx) (Id 'KTx)
    deriving stock (Data, Eq, Show)


-- | ロックの保持者（@owner.json@）。@owl status@・@owl unlock@ で表示する。
data LockOwner = LockOwner {
    ownerProcess :: Integer
    , ownerPeer :: UUID
    , ownerSince :: UTCTime
    }
    deriving stock (Eq, Show)


storeDir
    , objectsDir
    , manifestsDir
    , localDir
    , lockDir
    , tmpDir
    , stateDir
    , runDir
        :: FilePath -> FilePath
storeDir root = root </> "store"
objectsDir root = storeDir root </> "objects"
manifestsDir root = storeDir root </> "manifests"
localDir root = root </> ".owl"
lockDir root = localDir root </> "lock"
tmpDir root = localDir root </> "tmp"
stateDir root = localDir root </> "state"
runDir root = localDir root </> "run"


-- | 環境の失敗（IO 例外）を 'StoreError' に変換する。非同期例外は捕捉しない。
guarded :: IO (Either StoreError a) -> IO (Either StoreError a)
guarded action = either (Left . StoreFailed . detailReason . show) id <$> try @IOException action


-- | @.owl/lock/@ を作って（ディレクトリの作成は原子的）保持者を書き、@action@ の後に必ず解除する。
withLock :: FilePath -> UUID -> IO (Either StoreError a) -> IO (Either StoreError a)
withLock root peer action = do
    createDirectoryIfMissing True (localDir root)
    acquired <- tryJust (guard . isAlreadyExistsError) (createDirectory lock)
    case acquired of
        Left () -> Left . Locked lock <$> lockOwner root
        Right () ->
            ( do
                pid <- getCurrentPid
                now <- getCurrentTime
                LBS.writeFile
                    (lock </> ownerFile)
                    (Aeson.encode (ownerValue (LockOwner (fromIntegral pid) peer now)))
                action
            )
                `finally` removeDirectoryRecursive lock
    where
        lock = lockDir root


{- | 中断で残ったロックを利用者の指示で解除する（9.5.3、@owl unlock --force@）。解除したロックの保持者を返す。
ロックがなければ何もしない。
-}
unlock :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlock root = guarded do
    exists <- doesDirectoryExist (lockDir root)
    if not exists
        then pure (Right Nothing)
        else do
            owner <- lockOwner root
            removeDirectoryRecursive (lockDir root)
            pure (Right owner)


lockOwner :: FilePath -> IO (Maybe LockOwner)
lockOwner root = do
    bytes <- try @IOException (readStrict (lockDir root </> ownerFile))
    pure (either (const Nothing) (Aeson.parseMaybe ownerParser <=< Aeson.decodeStrict) bytes)
    where
        ownerParser = Aeson.withObject "owner" \o -> LockOwner <$> o .: "pid" <*> o .: "peer" <*> o .: "since"


ownerFile :: FilePath
ownerFile = "owner.json"


ownerValue :: LockOwner -> Aeson.Value
ownerValue o = object ["pid" .= ownerProcess o, "peer" .= ownerPeer o, "since" .= ownerSince o]


{- | @.owl/tmp/@ に書いてディスクへ同期し、@final@ へ名前を変える（同じボリューム内の原子的な置換）。
名前の変更も永続化する。@replace@ が偽なら、既にある @final@ を置き換えない（失敗する）。
-}
writeDurably :: FilePath -> Bool -> FilePath -> LBS.ByteString -> IO ()
writeDurably root replace final bytes = do
    createDirectoryIfMissing True (tmpDir root)
    LBS.writeFile temporary bytes
    syncFile temporary
    created <- missingDirectories (takeDirectory final)
    createDirectoryIfMissing True (takeDirectory final)
    renameDurably replace temporary final
    -- 作ったフォルダの名前も、親のフォルダに永続化する
    traverse_ (syncDirectory . takeDirectory) created
    where
        temporary = tmpDir root </> takeFileName final


-- | 中断した書込の一時ファイル（存在しない扱い。利用者が確認して削除する。自動では削除しない）。
leftovers :: FilePath -> IO [FilePath]
leftovers root = do
    exists <- doesDirectoryExist (tmpDir root)
    if exists then sort . map (tmpDir root </>) <$> listDirectory (tmpDir root) else pure []


-- | 厳格に読む（遅延読込はファイルを開いたままにし、Windows では名前の変更・削除を妨げる）。
readStrict :: FilePath -> IO ByteString
readStrict = BS.readFile


-- * ディスクへの同期


-- | 書き込んだファイルをディスクへ同期する。
syncFile :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncFile path = withBinaryFile path ReadWriteMode \h -> withHandleToHANDLE h flushFileBuffers
#else
syncFile path = bracket (openFd path WriteOnly defaultFileFlags) closeFd fileSynchronise
#endif


{- | 名前を変え、その変更を電源断の後にも残るようにする。
POSIX では名前の変更は親のフォルダの項目なので、変更の後に親のフォルダを同期する（POSIX の名前の変更は常に置き換える。
置き換えない書込は、呼び出す側が先に存在を確かめる）。Windows では書き込みを待つ指定（@MOVEFILE_WRITE_THROUGH@）で移す。
-}
renameDurably :: Bool -> FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
renameDurably replace from to =
    moveFileEx from (Just to) (if replace then moveFileWriteThrough .|. moveFileReplaceExisting else moveFileWriteThrough)
#else
renameDurably replace from to = do
    exists <- doesFileExist to
    if exists && not replace
        then ioError (userError ("already exists: " <> to))
        else renameFile from to >> syncDirectory (takeDirectory to)
#endif


-- | フォルダの項目（名前の作成・変更）をディスクへ同期する。Windows では 'renameDurably' が担うので何もしない。
syncDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncDirectory _ = pure ()
#else
syncDirectory dir = bracket (openFd dir ReadOnly defaultFileFlags) closeFd fileSynchronise
#endif

#if defined(mingw32_HOST_OS)
-- | @MOVEFILE_WRITE_THROUGH@・@MOVEFILE_REPLACE_EXISTING@（Win32 の MoveFileExW。Win32 パッケージは公開していない）。
moveFileWriteThrough, moveFileReplaceExisting :: MoveFileFlag
moveFileWriteThrough = 0x8
moveFileReplaceExisting = 0x1
#endif


-- | まだないフォルダ（浅い順）。作った後に、それぞれの親を同期するために使う。
missingDirectories :: FilePath -> IO [FilePath]
missingDirectories dir = do
    exists <- doesDirectoryExist dir
    if exists || takeDirectory dir == dir
        then pure []
        else (<> [dir]) <$> missingDirectories (takeDirectory dir)
