-- | 原本の取込・照合・提示の IO。正本への更新は必ず runUseCase を通す。
module Infrastructure.Originals
    ( OriginalError (..)
    , StorageError (..)
    , Search (..)
    , IndexStatus (..)
    , registerDisk
    , registerNas
    , registerS3
    , putOriginalToS3
    , recordDiscoveredLocation
    , importOriginal
    , searchOriginals
    , rebuildIndex
    , verifyOriginals
    , verifySelected
    , exportOriginals
    , checkOriginals
    , defaultDisk
    , readLocalOriginal
    , recordFetchedOriginalFile
    )
where

import Control.Monad (forM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.List (isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime)
import System.Directory
    ( canonicalizePath
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , pathIsSymbolicLink
    )
import System.FilePath (pathSeparator, takeExtension, takeFileName, (</>))

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Csv qualified as Csv
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Compliance.RecordInspectionExport
import Application.Command.Evidence.ImportOriginal
import Application.Command.Storage.RecordDiscoveredOriginal (recordDiscoveredOriginal)
import Application.Command.Storage.RecordFetchedOriginal (recordFetchedOriginal)
import Application.Command.Storage.RegisterStorage (registerStorage)
import Application.Command.Storage.VerifyOriginal
import Application.Port.Compliance.RecordInspectionExport
import Application.Port.Evidence.ImportOriginal
import Application.Port.Storage.RecordDiscoveredOriginal
import Application.Port.Storage.RecordFetchedOriginal
import Application.Port.Storage.RegisterStorage (RegisterStorageRequest (..))
import Application.Port.Storage.VerifyOriginal
import Domain.Book (bookEvidence, bookStorage)
import Domain.Shared.Actor (actorNameText)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (readCredential, writeCredential)
import Infrastructure.ExportFile (renderExport)
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
import Infrastructure.Storage.Local
import Infrastructure.Storage.Nas (NasProtocol, checkMarker, nasInput, writeMarker)
import Infrastructure.Storage.Registry
    ( ProviderConfig (..)
    , loadProviderConfigs
    , saveProviderConfig
    )
import Infrastructure.Storage.S3
    ( S3Config
    , S3Credentials
    , decodeCredentials
    , encodeCredentials
    , getObject
    , httpTransport
    , putObject
    , s3Identity
    , s3Input
    )
import Infrastructure.Storage.Sealed (openOriginal, sealOriginal)
import Infrastructure.Store.BookKey
    ( currentDataKey
    , currentEvidenceKey
    , evidenceKeyAt
    , openLocator
    , sealLocator
    , validLocator
    )
import Infrastructure.Store.SearchIndex
import Query.Compliance.InspectionExport
import Query.EvidenceSearch
import Query.Export
    ( ExportFormat (ExportJson)
    , ExportScope (..)
    , emptyExportScope
    , inspectionExport
    )
import Query.Traceability (projectTrace)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data OriginalError
    = StorageProblem StorageError
    | CommitFailed Failure
    | KeyUnavailable
    | AlreadyRegistered E.EvidenceId
    | InvalidPeriod
    | OutputMismatch
    | NoLocation
    | -- | 保存先の設定（接続先・認証情報）が使えない
      BadStorageConfig
    deriving stock (Eq, Show)


type Operation = ExceptT OriginalError IO


defaultDisk :: OpenBook -> FilePath
defaultDisk b = openedRoot b </> "originals"


storage :: IO (Either StorageError a) -> Operation a
storage = withExceptT StorageProblem . ExceptT


commit :: IO (Either Failure a) -> Operation a
commit = withExceptT CommitFailed . ExceptT


registerDisk
    :: OpenBook -> S.ProviderType -> FilePath -> IO (Either OriginalError (OpenBook, S.StorageId))
registerDisk b kind disk = runExceptT do
    unless
        (kind `elem` [S.LocalFilesystem, S.ExternalDisk])
        (throwError (StorageProblem (UnsupportedOperation S.WriteObject)))
    storage (storageIO (createDirectoryIfMissing True disk))
    input <- storage (localInput disk)
    let
        request = RegisterStorageRequest input {S.providerType = kind}
    commit (runUseCase b \env st -> registerStorage env st request)


{- | NAS（SMB・NFS）を登録する（9.12.1）。マウント済みのフォルダに識別マーカーを置き、
接続設定は端末ローカルに保存する。マウントされていないフォルダは作らない。
-}
registerNas
    :: OpenBook
    -> NasProtocol
    -> T.Text
    -> T.Text
    -> FilePath
    -> IO (Either OriginalError (OpenBook, S.StorageId))
registerNas b protocol server share mount = runExceptT do
    input <- either (const (throwError BadStorageConfig)) pure (nasInput protocol server share)
    storage (writeMarker mount (S.identity input))
    saved <-
        liftIO
            ( saveProviderConfig
                (openedRoot b)
                (S.identity input)
                (NasProviderConfig protocol server share mount)
            )
    either (throwError . StorageProblem) pure saved
    commit (runUseCase b \env st -> registerStorage env st (RegisterStorageRequest input))


{- | S3 互換を登録する（9.12.1）。認証情報は OS の資格情報ストアへ、
接続設定は端末ローカルへ保存する。正本には識別情報だけが記録される。
-}
registerS3
    :: OpenBook
    -> S3Config
    -> S3Credentials
    -> IO (Either OriginalError (OpenBook, S.StorageId))
registerS3 b config credentials = runExceptT do
    repository <- maybe (throwError BadStorageConfig) pure (openedRepository b)
    let
        identity = s3Identity config
    stored <-
        liftIO
            ( writeCredential
                (openedKeys b)
                (unId repository)
                (openedPeer b)
                ("storage/" <> T.unpack (S.storageIdentityText identity))
                (BA.convert (encodeCredentials credentials))
            )
    either (const (throwError BadStorageConfig)) pure stored
    saved <-
        liftIO (saveProviderConfig (openedRoot b) identity (S3ProviderConfig config))
    either (throwError . StorageProblem) pure saved
    commit
        ( runUseCase b \env st ->
            registerStorage env st (RegisterStorageRequest (s3Input config))
        )
    where
        unId (Id uuid) = uuid


-- | 登録済み保存先の接続設定（端末ローカル）。
providerConfig :: OpenBook -> S.StorageProvider -> IO (Either StorageError (Maybe ProviderConfig))
providerConfig b provider = do
    loaded <- loadProviderConfigs (openedRoot b)
    pure
        ( fmap
            (Map.lookup (S.storageIdentityText (S.identity (S.storageInput provider))))
            loaded
        )


-- | S3 の認証情報を OS の資格情報ストアから読む。なければ 'Nothing'。
s3Credentials :: OpenBook -> S.StorageIdentity -> IO (Maybe S3Credentials)
s3Credentials b identity = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repository) -> do
        stored <-
            readCredential
                (openedKeys b)
                repository
                (openedPeer b)
                ("storage/" <> T.unpack (S.storageIdentityText identity))
        pure case stored of
            Right (Just bytes) -> decodeCredentials (BA.convert bytes)
            _ -> Nothing


{- | 原本を S3 互換へ暗号化して置き、所在と検証を記録する（9.12.2）。
自端末の保存先にある原本だけを複製する（自動複製はしない。利用者の明示的な操作）。
-}
putOriginalToS3
    :: OpenBook
    -> FilePath
    -- ^ 自端末の保存先
    -> E.EvidenceId
    -> S.StorageId
    -> IO (Either OriginalError OpenBook)
putOriginalToS3 b disk evidenceId storageId = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    provider <-
        maybe
            (throwError BadStorageConfig)
            pure
            (S.findStorage storageId (bookStorage (openedState b)))
    unless
        (S.providerType (S.storageInput provider) == S.ObjectStorage)
        (throwError BadStorageConfig)
    unless
        (S.supportsAny [S.WriteObject] provider)
        (throwError (StorageProblem (UnsupportedOperation S.WriteObject)))
    config <- s3ConfigOf b provider
    credentials <-
        liftIO (s3Credentials b (S.identity (S.storageInput provider)))
            >>= maybe (throwError BadStorageConfig) pure
    bytes <-
        liftIO (readLocalOriginal b disk evidenceId)
            >>= maybe (throwError NoLocation) pure
    unless (E.hashContent bytes == E.contentHash evidence) (throwError OutputMismatch)
    eek <- liftIO (currentEvidenceKey b) >>= maybe (throwError KeyUnavailable) pure
    let
        artifact = E.artifactId (E.originalArtifact evidence)
        key = T.pack (objectName evidenceId artifact)
    sealed <-
        liftIO (sealOriginal eek evidenceId artifact bytes)
            >>= maybe (throwError KeyUnavailable) pure
    transport <- storage (httpTransport config)
    now <- liftIO getCurrentTime
    storage (putObject transport config credentials now key sealed)
    -- 置いたものを読み直して復号し、ハッシュを照合してから所在を記録する。
    fetched <- storage (getObject transport config credentials now key)
    opened <-
        liftIO (openOriginal (evidenceKeyAt b) evidenceId artifact fetched)
            >>= maybe (throwError OutputMismatch) pure
    unless (E.hashContent opened == E.contentHash evidence) (throwError OutputMismatch)
    recorded <- liftIO (recordDiscoveredLocation b evidenceId storageId key (E.hashContent opened))
    either throwError pure recorded


s3ConfigOf :: OpenBook -> S.StorageProvider -> Operation S3Config
s3ConfigOf b provider = do
    loaded <- liftIO (providerConfig b provider)
    case loaded of
        Right (Just (S3ProviderConfig config)) -> pure config
        _ -> throwError BadStorageConfig


-- | 発見・複製した原本の所在と検証を記録する。既にその保存先に所在があれば記録しない。
recordDiscoveredLocation
    :: OpenBook
    -> E.EvidenceId
    -> S.StorageId
    -> T.Text
    -- ^ 保存先の中の場所（平文。暗号化して記録する）
    -> E.ContentHash
    -- ^ 観測したハッシュ
    -> IO (Either OriginalError OpenBook)
recordDiscoveredLocation b evidenceId storageId locator observed = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    let
        existing =
            [ l
            | l <- locationsOf b evidence
            , S.locationStorage (S.locationInput l) == storageId
            ]
    if not (null existing)
        then pure b
        else do
            key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
            sealed <-
                liftIO (sealLocator key (TE.encodeUtf8 locator))
                    >>= maybe (throwError KeyUnavailable) pure
            fst
                <$> commit
                    ( runUseCase b \env st ->
                        recordDiscoveredOriginal
                            env
                            st
                            ( RecordDiscoveredOriginalRequest
                                evidenceId
                                storageId
                                sealed
                                (actorNameText (openedActor b))
                                (E.contentHash evidence)
                                observed
                            )
                    )


{- | 取込先フォルダの保存先。登録済み NAS のマウント先ならその保存先とし
（マーカーも確かめる）、そうでなければローカルとして識別する。
NAS のマウント先をローカルディスクとして記録しないため。
-}
providerForDisk :: OpenBook -> FilePath -> Operation S.StorageInput
providerForDisk b disk = do
    loaded <- liftIO (loadProviderConfigs (openedRoot b))
    configs <- either (throwError . StorageProblem) pure loaded
    canonical <- storage (storageIO (canonicalizePath disk))
    found <- liftIO (traverse (matchNas canonical) (Map.elems configs))
    case [input | Just input <- found] of
        input : _ -> pure input
        [] -> storage (localInput disk)
    where
        matchNas canonical = \case
            NasProviderConfig protocol server share mount -> do
                mountCanonical <-
                    either (const Nothing) Just
                        <$> storageIO (canonicalizePath mount)
                case nasInput protocol server share of
                    Right input
                        | mountCanonical == Just canonical
                        , any
                            (\provider -> S.identity (S.storageInput provider) == S.identity input)
                            (S.findAllStorage (bookStorage (openedState b))) -> do
                            mounted <- checkMarker disk (S.identity input)
                            pure (if mounted then Just input else Nothing)
                    _ -> pure Nothing
            S3ProviderConfig _ -> pure Nothing


importOriginal
    :: OpenBook
    -> FilePath
    -> FilePath
    -> E.DocumentFields
    -> IO (Either OriginalError (OpenBook, E.EvidenceId))
importOriginal b disk file fields = runExceptT do
    bytes <- storage (storageIO (BS.readFile file))
    let
        hash = E.hashContent bytes
        evidence = bookEvidence (openedState b)
    case E.findEvidenceByHash hash evidence of
        Just existing -> throwError (AlreadyRegistered (E.evidenceId existing))
        Nothing -> pure ()
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- providerForDisk b disk
    candidates <- storage (storageIO (orphans disk evidence))
    reused <- liftIO (findIntact hash candidates)
    (e, a) <- maybe (liftIO ((,) <$> generateId <*> generateId)) pure reused
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName e a))))
            >>= maybe (throwError KeyUnavailable) pure
    when (isNothing reused) (storage (writeOriginal disk e a bytes))
    now <- liftIO getCurrentTime
    let
        acquisition = E.Acquisition E.ElectronicTransaction now (openedActor b) Nothing Nothing
        media = case T.toLower (T.pack (takeExtension file)) of
            ".pdf" -> "application/pdf"
            ".csv" -> "text/csv"
            ".xml" -> "application/xml"
            ".eml" -> "message/rfc822"
            _ -> "application/octet-stream"
        input =
            E.EvidenceInput
                a
                hash
                (fromIntegral (BS.length bytes))
                media
                (T.pack (takeFileName file))
                acquisition
                (E.OtherBusinessDocument "electronic")
                Nothing
    commit
        ( runUseCase b \env st -> acquireOriginal env st (ImportOriginalRequest e input fields provider locator)
        )
    where
        findIntact _ [] = pure Nothing
        findIntact hash (pair@(e, a) : rest) = do
            content <- readOriginal disk e a
            if fmap E.hashContent content == Right hash then pure (Just pair) else findIntact hash rest


checkOriginals :: OpenBook -> FilePath -> IO (Either StorageError [(E.EvidenceId, E.ArtifactId)])
checkOriginals b disk = storageIO (orphans disk (bookEvidence (openedState b)))


locationsOf :: OpenBook -> E.Evidence -> [S.StorageLocation]
locationsOf b e = S.findActiveLocationsOf (E.evidenceId e) (bookStorage (openedState b))


readLocation
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> S.StorageLocation
    -> IO (Either StorageError BS.ByteString)
readLocation b disk local location = case S.findStorage (S.locationStorage input) (bookStorage (openedState b)) of
    Just provider
        | not (S.supportsAny [S.ReadObject] provider) ->
            pure (Left (UnsupportedOperation S.ReadObject))
        | S.providerType (S.storageInput provider) == S.ObjectStorage ->
            readS3Location b provider e a
        | S.providerType (S.storageInput provider) == S.NetworkFilesystem -> do
            -- マウント先が登録済みの共有か、マーカーで確かめてから読む。
            mounted <- checkMarker disk (S.identity (S.storageInput provider))
            if mounted then readChecked else pure (Left ProviderUnreachable)
        | Right actual <- local
        , S.identity actual == S.identity (S.storageInput provider) ->
            readChecked
    _ -> pure (Left ProviderUnreachable)
    where
        input = S.locationInput location
        e = S.locationEvidence input
        a = S.locationArtifact input
        readChecked = do
            opened <- openLocator b (S.locationLocator input)
            case opened >>= either (const Nothing) Just . TE.decodeUtf8' of
                Just locator
                    | locator == T.pack (objectName e a) -> readOriginal disk e a
                    | safeRelativeLocator locator -> readDiscovered disk locator
                _ -> pure (Left ProviderFailure)


{- | 走査で見つけた所在として読んでよい相対パスか。絶対パス・上位への移動・
区切り文字の混入を弾く（hushway の候補の検査と同じ規則）。
-}
safeRelativeLocator :: Text -> Bool
safeRelativeLocator locator =
    not (T.null locator)
        && T.length locator <= 4096
        && not (T.isPrefixOf "/" locator)
        && not (T.any (\c -> c == '\\' || c == '\0') locator)
        && all (\part -> not (T.null part) && part /= "." && part /= "..") (T.splitOn "/" locator)


-- | 発見した所在のファイルを読む。保存先の外へ出るシンボリックリンクは読まない。
readDiscovered :: FilePath -> Text -> IO (Either StorageError BS.ByteString)
readDiscovered disk locator = do
    online <- doesDirectoryExist disk
    if not online
        then pure (Left ProviderUnreachable)
        else storageIO do
            root <- canonicalizePath disk
            let
                path = foldl (</>) disk (map T.unpack (T.splitOn "/" locator))
            link <- pathIsSymbolicLink path
            when link (fail "symbolic link")
            actual <- canonicalizePath path
            when (not (root `isPathPrefixOf` actual)) (fail "outside storage")
            BS.readFile actual
    where
        isPathPrefixOf root path =
            root == path || (root <> [pathSeparator]) `isPrefixOf` path


-- | S3 互換にある原本を読む。復号できなければ失敗として返す（平文として扱わない）。
readS3Location
    :: OpenBook
    -> S.StorageProvider
    -> E.EvidenceId
    -> E.ArtifactId
    -> IO (Either StorageError BS.ByteString)
readS3Location b provider evidenceId artifact = do
    loaded <- providerConfig b provider
    case loaded of
        Right (Just (S3ProviderConfig config)) -> do
            credentials <- s3Credentials b (S.identity (S.storageInput provider))
            case credentials of
                Nothing -> pure (Left PermissionDenied)
                Just creds -> do
                    transport <- httpTransport config
                    case transport of
                        Left problem -> pure (Left problem)
                        Right sender -> do
                            now <- getCurrentTime
                            fetched <-
                                getObject
                                    sender
                                    config
                                    creds
                                    now
                                    (T.pack (objectName evidenceId artifact))
                            case fetched of
                                Left problem -> pure (Left problem)
                                Right sealed -> do
                                    opened <- openOriginal (evidenceKeyAt b) evidenceId artifact sealed
                                    pure (maybe (Left BadHash) Right opened)
        _ -> pure (Left ProviderUnreachable)


verifyOriginals
    :: OpenBook -> FilePath -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifyOriginals b disk = verifySelected b disk Nothing Nothing (\_ _ -> pure ())


verifySelected
    :: OpenBook
    -> FilePath
    -> Maybe E.EvidenceId
    -> Maybe S.StorageId
    -> (E.EvidenceId -> S.VerificationResult -> IO ())
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifySelected b disk wanted provider progress = runExceptT do
    local <- liftIO (localInput disk)
    let
        tasks =
            [ (e, l)
            | e <- E.findAllEvidence (bookEvidence (openedState b))
            , all (== E.evidenceId e) wanted
            , l <- locationsOf b e
            , all (== S.locationStorage (S.locationInput l)) provider
            ]
    when (null tasks) (throwError NoLocation)
    let
        go session results [] = pure (session, reverse results)
        go session results ((e, l) : rest) = do
            bytes <- liftIO (readLocation session disk local l)
            let
                request =
                    VerifyOriginalRequest (S.locationId l) (E.contentHash e) (first asResult (E.hashContent <$> bytes))
            (saved, result) <- commit (runUseCase session \env st -> verifyOriginal env st request)
            liftIO (progress (E.evidenceId e) result)
            go saved (result : results) rest
    go b [] tasks


exportOriginals
    :: OpenBook
    -> FilePath
    -> Day
    -> Day
    -> FilePath
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
exportOriginals b disk start end out = runExceptT do
    period <- maybe (throwError InvalidPeriod) pure (mkDateRange start end)
    let
        state = openedState b
        rows = inspectionRows period state
    -- 完全版（FR-INS-005）の区画を先に作る。履歴を再生できなければ、
    -- 原本だけの一式を完全なものとして渡さない。
    complete <- case projectTrace (openedTxHistory b) of
        Left _ -> throwError OutputMismatch
        Right projection ->
            case inspectionExport
                ExportJson
                emptyExportScope {scopeFrom = Just start, scopeTo = Just end}
                state
                projection of
                Left _ -> throwError OutputMismatch
                Right document -> pure (renderExport [] document)
    storage (storageIO (createDirectory out >> createDirectory (out </> "originals")))
    local <- liftIO (localInput disk)
    entries <- forM rows \row -> do
        let
            e = original row
            locations = locationsOf b e
            sources = map (S.locationStorage . S.locationInput) locations
            name = objectName (E.evidenceId e) (E.artifactId (E.originalArtifact e))
        outcome <-
            if isNothing (transactionDay row)
                then pure (Left (S.NotPerformed "UnconfirmedDate"))
                else liftIO do
                    result <- copyChecked b disk local (out </> "originals" </> name) e locations
                    pure (first asResult result)
        let
            path = either (const "") (const ("originals/" <> T.pack name)) outcome
            result = case outcome of
                Left problem -> problem
                Right ()
                    | isJust (amount row) && isJust (counterparty row) -> S.Passed
                    | otherwise -> S.NotPerformed "IncompleteFields"
        pure ((E.evidenceId e, result), InspectionRow row sources path result)
    let
        table = map snd entries
        results = map fst entries
        csv = LBS.toStrict (Csv.encode (columns : map (values period) table))
    saveChecked (out </> "index.csv") csv
    saveChecked (out </> "index.txt") (TE.encodeUtf8 (printable period table))
    saveChecked (out </> "complete.json") complete
    case NE.nonEmpty results of
        Nothing -> pure (b, [])
        Just items -> do
            (saved, ()) <-
                commit (runUseCase b \env st -> recordInspectionExport env st (InspectionRequest period items))
            pure (saved, map snd results)
    where
        saveChecked path bytes = do
            actual <- storage (storageIO (BS.writeFile path bytes >> BS.readFile path))
            unless (actual == bytes) (throwError OutputMismatch)


copyChecked
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> FilePath
    -> E.Evidence
    -> [S.StorageLocation]
    -> IO (Either StorageError ())
copyChecked b disk local target e = go ObjectMissing
    where
        go reason [] = pure (Left reason)
        go reason (l : ls) =
            readLocation b disk local l >>= \case
                Left err -> go (reasonFor err) ls
                Right bytes
                    | E.hashContent bytes /= E.contentHash e -> go BadHash ls
                    | otherwise -> do
                        saved <- storageIO (BS.writeFile target bytes >> BS.readFile target)
                        pure do
                            actual <- saved
                            unless (E.hashContent actual == E.contentHash e) (Left BadHash)
            where
                reasonFor err
                    | reason == BadHash = BadHash
                    | otherwise = err


-- | 自端末の保存先にある原本を読む（他の端末への提供用、9.11.8）。
readLocalOriginal :: OpenBook -> FilePath -> E.EvidenceId -> IO (Maybe BS.ByteString)
readLocalOriginal b disk evidenceId =
    case E.findEvidence evidenceId (bookEvidence (openedState b)) of
        Nothing -> pure Nothing
        Just evidence -> do
            local <- localInput disk
            let
                go [] = pure Nothing
                go (location : rest) =
                    readLocation b disk local location >>= \case
                        Right bytes
                            | E.hashContent bytes == E.contentHash evidence -> pure (Just bytes)
                        _ -> go rest
            go (locationsOf b evidence)


{- | 取得した原本を自端末の保存先に書き、所在と検証を同じ Tx で記録する（9.11.8）。
ハッシュが一致しなければ保存せず、所在と検証（Failed HashMismatch）を記録して失敗を返す。
-}
recordFetchedOriginalFile
    :: OpenBook
    -> FilePath
    -> E.EvidenceId
    -> T.Text
    -> BS.ByteString
    -> IO (Either OriginalError OpenBook)
recordFetchedOriginalFile b disk evidenceId custodian bytes = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    let
        observed = E.hashContent bytes
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- providerForDisk b disk
    let
        artifact = E.artifactId (E.originalArtifact evidence)
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName evidenceId artifact))))
            >>= maybe (throwError KeyUnavailable) pure
    let
        record =
            commit
                ( runUseCase b \env st ->
                    recordFetchedOriginal
                        env
                        st
                        ( RecordFetchedOriginalRequest
                            evidenceId
                            provider
                            locator
                            custodian
                            (E.contentHash evidence)
                            observed
                        )
                )
    if observed == E.contentHash evidence
        then do
            storage (writeOriginal disk evidenceId artifact bytes)
            fst <$> record
        else do
            _ <- record
            throwError OutputMismatch
