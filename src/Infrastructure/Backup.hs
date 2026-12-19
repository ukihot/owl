{-# LANGUAGE MultiWayIf #-}

{- | バックアップと復元（設計書 9.14、NFR-BKP-001〜005、AC-091）。Git などの外部ツールを使わない。

@
\<帳簿のフォルダ名\>-\<日時\>.owlbak/
  owl.toml                帳簿の識別
  store/                  正本のすべてのオブジェクトと Manifest（保存したバイト列のまま）
  backup-manifest.json    目録（平文。秘密・会計データを含めない）
@

* 目録の 'ObjectHash'（@sha256/object/1@）と大きさで、鍵なしでバックアップの完全性を照合できる（'verifyBackup'）。
* 復元の照合は、目録に記録した正本の末端（Tx ID と 'TxDigest'）と件数を、復元した帳簿のものと比べる。
  末端の 'TxDigest' は親の 'TxDigest' の連鎖ですべての Tx を覆い、帳簿の状態は Tx から決定論的に再生されるので、
  一致すれば試算表・確定報告を含む会計の状態も一致する（NFR-BKP-004）。
* 原本（証憑）は含めない。保存先（Storage Provider）に置くもので、@--with-originals@ は原本を含むバックアップ形式に対応するまで 'OriginalsUnsupported' で断る（未対応の操作を成功として扱わない）。
* 端末ローカル領域（@.owl/@）・派生データ・秘密鍵は含めない。

目録そのものは平文だが、そのハッシュと末端を署名・暗号化した要約（@sealed@）を併記し、復元時に照合する。
-}
module Infrastructure.Backup
    ( BackupError (..)
    , BackupDamage (..)
    , BackupReport (..)
    , RestoreReport (..)
    , backupFormat
    , backupManifestFile
    , backupBook
    , verifyBackup
    , restoreBook
    )
where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, unless, when)
import Data.Aeson (Value, object, (.:), (.:?), (.=))
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.Foldable (for_, toList)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , makeAbsolute
    , pathIsSymbolicLink
    , removeDirectory
    , removeDirectoryRecursive
    , removeFile
    , renameDirectory
    )
import System.FilePath (dropTrailingPathSeparator, makeRelative, takeDirectory, takeFileName, (</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, bookEvidence, lineageTips)
import Domain.Shared.Digest (ObjectHash, TxDigest, sha256)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored, version)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout
    ( StoreError
    , StoreReason (..)
    , detailReason
    , manifestsDir
    , readStrict
    , storeDir
    )
import Infrastructure.Store.Object (decodeObject, encodeObject, objectFiles, objectPath)
import Infrastructure.Store.Tx (LoadReport, StoredBook (..), StoredTx (..), loadBook)

import Domain.Evidence qualified as Evidence


data BackupError
    = -- | 帳簿を読めない（第 7 章の検証に通らない）。先に @owl check@ で直す
      BackupStore StoreError
    | -- | 帳簿のフォルダでない（@owl.toml@ がない）
      NotABook FilePath
    | -- | 原本を含むバックアップ形式には未対応
      OriginalsUnsupported
    | -- | 書き先が既にある（既存のバックアップ・帳簿を上書きしない。NFR-BKP-005）
      TargetExists FilePath
    | -- | バックアップの目録を読めない
      NotABackup FilePath StoreReason
    | -- | バックアップの中身が目録と合わない
      BackupDamaged [BackupDamage]
    | -- | 復元した帳簿が検証に通らない
      RestoredUnreadable StoreError
    | -- | ファイル操作の失敗（権限・容量など）
      BackupFailed StoreReason
    deriving stock (Eq, Show)


data BackupDamage
    = MissingFile FilePath
    | -- | ハッシュか大きさが目録と違う
      AlteredFile FilePath
    | -- | 目録にないファイル
      UnlistedFile FilePath
    | -- | シンボリックリンク・ジャンクション。バックアップの外を指しうるので辿らない
      LinkedFile FilePath
    | -- | @owl.toml@ の帳簿が目録の帳簿と違う
      ForeignIdentity
    deriving stock (Eq, Show)


data BackupReport = BackupReport {
    backupPath :: FilePath
    , backupObjects :: Int
    , backupTxCount :: Int
    , backupOriginalsLeft :: Int
    -- ^ 含めなかった原本（証憑）の数。保存先から別に保全する（NFR-BKP-002）
    }
    deriving stock (Eq, Show)


data RestoreReport = RestoreReport {
    restoredPath :: FilePath
    , restoredTxCount :: Int
    , restoredMatches :: Bool
    -- ^ 末端の 'TxDigest' と件数が、バックアップ時の正本と一致した
    , restoredReport :: LoadReport
    }
    deriving stock (Eq, Show)


backupFormat :: Int
backupFormat = 2


backupManifestFile :: FilePath -> FilePath
backupManifestFile dir = dir </> "backup-manifest.json"


-- | 目録。
data Catalog = Catalog {
    catalogRepository :: BookId
    , catalogObjects :: Map UUID (ObjectHash, Int)
    , catalogManifests :: Map UUID (ObjectHash, Int)
    , catalogRecovery :: Maybe (ObjectHash, Int)
    , catalogTips :: Map (Id 'KTx) TxDigest
    , catalogTxCount :: Int
    }
    deriving stock Eq


{- | @dest@ の下に @<帳簿のフォルダ名>-<日時>.owlbak@ を作る。帳簿をすべて検証してから、一時フォルダに書き、
ディスクへ同期し（ファイルの複製は 'copyFile'）、目録を照合してから名前を変える。
-}
backupBook
    :: KeyStore -> FilePath -> UUID -> Bool -> FilePath -> UTCTime -> IO (Either BackupError BackupReport)
backupBook keys book peer withOriginals dest now
    | withOriginals = pure (Left OriginalsUnsupported)
    | otherwise = guardedIO do
        loaded <- verifiedBook keys book peer
        case loaded of
            Left e -> pure (Left e)
            Right (repository, stored) -> do
                folder <- takeFileName . dropTrailingPathSeparator <$> makeAbsolute book
                let
                    name = folder <> "-" <> formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now <> ".owlbak"
                    final = dest </> name
                    temporary = dest </> ("." <> name <> ".tmp")
                taken <- (||) <$> doesDirectoryExist final <*> doesFileExist final
                -- 中断で残った作業用のフォルダも、利用者のものかもしれないので消さずに断る
                staging <- (||) <$> doesDirectoryExist temporary <*> doesFileExist temporary
                if
                    | taken -> pure (Left (TargetExists final))
                    | staging -> pure (Left (TargetExists temporary))
                    | otherwise -> do
                        catalog <- copyBook book temporary repository stored
                        objectId <- ($ 0) <$> newIdSupply
                        let
                            publicCatalog = encodeCatalog peer now catalog
                            signedSummary = encodeSummary peer publicCatalog catalog
                        sealed <-
                            encodeObject keys peer objectId repository "BackupSummary" signedSummary >>= either fail pure
                        BS.writeFile
                            (backupManifestFile temporary)
                            ( LBS.toStrict
                                ( canonicalJson
                                    ( object
                                        ["catalog" .= publicCatalog, "sealed" .= TE.decodeUtf8 (convertToBase Base16 (LBS.toStrict sealed))]
                                    )
                                )
                            )
                        checked <- verifyBackup temporary
                        case checked of
                            Left e -> pure (Left e)
                            Right _ -> do
                                renameDirectory temporary final
                                pure
                                    ( Right
                                        BackupReport {
                                            backupPath = final
                                            , backupObjects = Map.size (catalogObjects catalog)
                                            , backupTxCount = catalogTxCount catalog
                                            , backupOriginalsLeft = length (Evidence.findAllEvidence (bookEvidence (storedState stored)))
                                            }
                                    )


-- | 目録と中身を照合する（鍵は要らない）。照合した保存オブジェクトの数を返す。
verifyBackup :: FilePath -> IO (Either BackupError Int)
verifyBackup dir = guardedIO do
    present <- doesFileExist (backupManifestFile dir)
    if not present
        then pure (Left (NotABackup dir BackupManifestMissing))
        else verifyPresent dir


verifyPresent :: FilePath -> IO (Either BackupError Int)
verifyPresent dir = do
    raw <- try @IOException (readStrict (backupManifestFile dir))
    case first show raw >>= Aeson.eitherDecodeStrict >>= Aeson.parseEither decodeBackup of
        Left reason -> pure (Left (NotABackup dir (detailReason reason)))
        Right (_, catalog, _) -> do
            identity <- loadIdentity dir
            objects <- forM (Map.toList (catalogObjects catalog)) \(o, expected) -> check (objectPath dir o) expected
            manifests <- forM (Map.toList (catalogManifests catalog)) \(p, expected) -> check (manifestFile dir p) expected
            recovery <- maybe (pure []) (check (recoveryFile dir)) (catalogRecovery catalog)
            present <- filesBelow (storeDir dir)
            linked <- filterM isLink (identityFile dir : backupManifestFile dir : present)
            let
                listed =
                    map (objectPath dir) (Map.keys (catalogObjects catalog))
                        <> map (manifestFile dir) (Map.keys (catalogManifests catalog))
                        <> [recoveryFile dir | Just _ <- [catalogRecovery catalog]]
                unlisted = [UnlistedFile f | f <- present, f `notElem` listed]
                stranger = [ForeignIdentity | identity /= Right (Just (catalogRepository catalog))]
                damage = map LinkedFile linked <> concat objects <> concat manifests <> recovery <> unlisted <> stranger
            pure if null damage then Right (Map.size (catalogObjects catalog)) else Left (BackupDamaged damage)
    where
        check file (hash, size) = do
            exists <- doesFileExist file
            if not exists
                then pure [MissingFile file]
                else do
                    bytes <- readStrict file
                    pure [AlteredFile file | sha256 bytes /= hash || BS.length bytes /= size]


{- | バックアップを空の（またはない）フォルダ @dir@ に復元し、すべてを読み込んで検証する（9.14.2）。
既存の帳簿・ファイルを上書きしない。復元した帳簿は、この端末として登録し直すまで同期に参加しない。
-}
restoreBook :: KeyStore -> FilePath -> FilePath -> UUID -> IO (Either BackupError RestoreReport)
restoreBook keys backup dir peer = guardedIO do
    exists <- doesDirectoryExist dir
    occupied <- if exists then not . null <$> listDirectory dir else doesFileExist dir
    let
        temporary = dropTrailingPathSeparator dir <> ".restoring"
    staging <- (||) <$> doesDirectoryExist temporary <*> doesFileExist temporary
    checked <- verifyBackup backup
    case checked of
        _ | occupied -> pure (Left (TargetExists dir))
        -- 利用者のフォルダかもしれないので、作業用のフォルダが既にあれば消さずに断る
        _ | staging -> pure (Left (TargetExists temporary))
        Left e -> pure (Left e)
        Right _ -> do
            copyTree backup temporary
            -- 照合の後に差し替えられないよう、複製したものをもう一度照合する
            recopied <- verifyBackup temporary
            raw <- readStrict (backupManifestFile temporary)
            case (recopied, Aeson.eitherDecodeStrict raw >>= Aeson.parseEither decodeBackup) of
                (Left e, _) -> Left e <$ removeDirectoryRecursive temporary
                (_, Left reason) -> Left (NotABackup backup (detailReason reason)) <$ removeDirectoryRecursive temporary
                (Right _, Right (catalogBody, catalog, sealed)) -> do
                    loaded <- loadBook keys temporary peer
                    summary <- decodeObject keys peer (catalogRepository catalog) Nothing sealed
                    case loaded of
                        Left e -> Left (RestoredUnreadable e) <$ removeDirectoryRecursive temporary
                        Right stored -> case summary >>= validateSummary catalogBody of
                            Left e -> Left (NotABackup backup (detailReason e)) <$ removeDirectoryRecursive temporary
                            Right (tips, count) -> do
                                removeFile (backupManifestFile temporary)
                                when exists (removeDirectory dir)
                                renameDirectory temporary dir
                                pure
                                    ( Right
                                        RestoreReport {
                                            restoredPath = dir
                                            , restoredTxCount = Map.size (storedTxs stored)
                                            , restoredMatches =
                                                tipsOf stored == tips
                                                    && Map.size (storedTxs stored) == count
                                            , restoredReport = storedReport stored
                                            }
                                    )
    where
        -- 帳簿の識別・正本・目録だけを複製する（それ以外のファイルは持ち込まない）
        copyTree from to = do
            createDirectoryIfMissing True to
            copyFile (identityFile from) (identityFile to)
            copyFile (backupManifestFile from) (backupManifestFile to)
            files <- filesBelow (storeDir from)
            for_ files \f -> do
                let
                    target = to </> makeRelative from f
                createDirectoryIfMissing True (takeDirectory target)
                copyFile f target


-- * 内部


verifiedBook :: KeyStore -> FilePath -> UUID -> IO (Either BackupError (BookId, StoredBook))
verifiedBook keys book peer = do
    loaded <- loadBook keys book peer
    pure case loaded of
        Left e -> Left (BackupStore e)
        Right stored -> maybe (Left (NotABook book)) (\r -> Right (r, stored)) (storedBookId stored)


-- | @owl.toml@ と @store/@ を複製し、目録を作る。
copyBook :: FilePath -> FilePath -> BookId -> StoredBook -> IO Catalog
copyBook book target repository stored = do
    createDirectoryIfMissing True target
    copyFile (identityFile book) (identityFile target)
    objects <- objectFiles book
    copiedObjects <- forM [(o, f) | (Just o, f) <- objects] \(o, f) -> (o,) <$> copied False f (objectPath target o)
    peers <- manifestPeers book
    copiedManifests <- forM peers \p -> (p,) <$> copied True (manifestFile book p) (manifestFile target p)
    recoveryExists <- doesFileExist (recoveryFile book)
    recovery <-
        if recoveryExists
            then Just <$> copied True (recoveryFile book) (recoveryFile target)
            else pure Nothing
    pure
        Catalog {
            catalogRepository = repository
            , catalogObjects = Map.fromList copiedObjects
            , catalogManifests = Map.fromList copiedManifests
            , catalogRecovery = recovery
            , catalogTips = tipsOf stored
            , catalogTxCount = Map.size (storedTxs stored)
            }
    where
        -- 保存オブジェクトは変わらないので、既にあれば複製しない。Manifest は置き換える
        copied replace from to = do
            present <- doesFileExist to
            unless (present && not replace) do
                createDirectoryIfMissing True (takeDirectory to)
                copyFile from to
            bytes <- readStrict to
            pure (sha256 bytes, BS.length bytes)


tipsOf :: StoredBook -> Map (Id 'KTx) TxDigest
tipsOf stored =
    Map.fromList
        [ (t, stxDigest s)
        | Just lineage <- [storedLineage stored]
        , t <- toList (lineageTips lineage)
        , Just s <- [Map.lookup t (storedTxs stored)]
        ]


manifestFile :: FilePath -> UUID -> FilePath
manifestFile root peer = manifestsDir root </> (UUID.toString peer <> ".owl")


manifestPeers :: FilePath -> IO [UUID]
manifestPeers root = do
    exists <- doesDirectoryExist (manifestsDir root)
    names <- if exists then listDirectory (manifestsDir root) else pure []
    pure
        [p | n <- names, Just p <- [UUID.fromString (takeWhile (/= '.') n)], n == UUID.toString p <> ".owl"]


-- | @dir@ の下のファイル。リンクは辿らず、それ自体を返す（照合で 'LinkedFile' にする）。
filesBelow :: FilePath -> IO [FilePath]
filesBelow dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then pure []
        else do
            entries <- map (dir </>) <$> listDirectory dir
            links <- filterM isLink entries
            let
                plain = filter (`notElem` links) entries
            files <- filterM doesFileExist plain
            dirs <- filterM doesDirectoryExist plain
            ((links <> files) <>) . concat <$> traverse filesBelow dirs


isLink :: FilePath -> IO Bool
isLink path = either (const False) id <$> try @IOException (pathIsSymbolicLink path)


encodeCatalog :: UUID -> UTCTime -> Catalog -> Value
encodeCatalog peer now c =
    object $
        [ "format" .= backupFormat
        , "repository" .= toStored (catalogRepository c)
        , "createdAt" .= toStored now
        , "createdBy" .= toStored peer
        , "objects" .= [entry ["id" .= toStored o] h | (o, h) <- Map.toAscList (catalogObjects c)]
        , "manifests" .= [entry ["peer" .= toStored p] h | (p, h) <- Map.toAscList (catalogManifests c)]
        , "originals" .= ([] :: [Value])
        ]
            <> ["recovery" .= entry [] recovery | Just recovery <- [catalogRecovery c]]
    where
        entry key (hash, size) = object (key <> ["hash" .= toStored hash, "size" .= size])


decodeCatalog :: Value -> Aeson.Parser Catalog
decodeCatalog = Aeson.withObject "backup-manifest" \o -> do
    version "バックアップの形式" backupFormat =<< o .: "format"
    Catalog
        <$> field o "repository"
        <*> (Map.fromList <$> (o .: "objects" >>= traverse (entry "id")))
        <*> (Map.fromList <$> (o .: "manifests" >>= traverse (entry "peer")))
        <*> (o .:? "recovery" >>= traverse (Aeson.withObject "recovery" payload))
        <*> pure Map.empty
        <*> pure 0
    where
        field o k = o .: k >>= either fail pure . parseStored
        payload o = (,) <$> field o "hash" <*> o .: "size"
        entry key = Aeson.withObject "entry" \o -> (,) <$> field o key <*> payload o


decodeBackup :: Value -> Aeson.Parser (Value, Catalog, BS.ByteString)
decodeBackup = Aeson.withObject "backup" \o -> do
    body <- o .: "catalog"
    sealed <- o .: "sealed" >>= either fail pure . convertFromBase Base16 . TE.encodeUtf8
    catalog <- decodeCatalog body
    pure (body, catalog, sealed)


catalogHash :: Value -> ObjectHash
catalogHash = sha256 . LBS.toStrict . canonicalJson


encodeSummary :: UUID -> Value -> Catalog -> Value
encodeSummary peer catalog c =
    object
        [ "peer" .= peer
        , "epoch" .= (1 :: Int)
        , "catalogHash" .= toStored (catalogHash catalog)
        , "tips"
            .= [object ["tx" .= toStored t, "digest" .= toStored d] | (t, d) <- Map.toAscList (catalogTips c)]
        , "txCount" .= catalogTxCount c
        ]


validateSummary :: Value -> (Text, Value) -> Either String (Map (Id 'KTx) TxDigest, Int)
validateSummary catalog (kind, summary) = do
    unless (kind == "BackupSummary") (Left "バックアップの暗号化区画が不正")
    Aeson.parseEither
        ( Aeson.withObject "summary" \o -> do
            digest <- field o "catalogHash"
            unless (digest == catalogHash catalog) (fail "バックアップ目録の署名が一致しません")
            tips <-
                o .: "tips" >>= traverse (Aeson.withObject "tip" \v -> (,) <$> field v "tx" <*> field v "digest")
            count <- o .: "txCount"
            pure (Map.fromList tips, count)
        )
        summary
    where
        field o k = o .: k >>= either fail pure . parseStored


guardedIO :: IO (Either BackupError a) -> IO (Either BackupError a)
guardedIO action = either (Left . BackupFailed . detailReason . show) id <$> try @IOException action
