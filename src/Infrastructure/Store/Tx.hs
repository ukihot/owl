{- | Canonical Store の Tx の追記と読込（設計書 9.3〜9.6）。

書込（'appendTx'、9.5.1）：

1. @.owl/lock/@ を作成する。既にあれば 'Locked'
2. 正本を読み直し、判断に使った状態の末端と一致することを確かめる（不一致なら 'Stale'）。完全性の問題があれば 'Unhealthy'
3. Tx の body を作り（親は Tx ID と 'TxDigest' の組）、Envelope に包んで一時ファイルに書き、ディスクへ同期する
4. @store/objects/@ へ名前を変える ＝ 確定
5. 新しい Manifest（@seq + 1@、末端を更新）を一時ファイルに書き、ディスクへ同期し、名前を変える。
   @manifest-seen.toml@ の自端末の値を更新する
6. ロックを解除する（例外でも必ず）

読込（'loadBook'、9.6.1）：@owl.toml@ → すべてのオブジェクトの Envelope と body（正規化・版）→ 自端末の Manifest →
目録の照合（9.4.2）→ 親の 'TxDigest' の照合 → 線形化 → 再生。

状態キャッシュ（9.13.1）：再生済み状態を DEK で暗号化して置き、接頭辞が一致すれば続きから再生する。
オブジェクトの復号と署名検証は毎回行う。
-}
module Infrastructure.Store.Tx
    ( StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LockOwner (..)
    , StoredBook (..)
    , StoredTx (..)
    , LoadReport (..)
    , appendTx
    , appendTxWithProofs
    , appendMigratedTx
    , loadBook
    , loadBookFull
    , storedTips
    , storedHistory
    , unlock
    )
where

import Control.Monad (foldM, when)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Actor.Registry (PasskeyEvidence)
import Domain.Book
import Domain.Book.State (recordTransaction)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , Permission (..)
    , hasPermissionAt
    , membershipEpoch
    , membershipOrganization
    , validAt
    , verifyOwnerRecovery
    )
import Domain.Shared.Digest (ManifestHash, TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.ActorValidation (validateActorTx)
import Infrastructure.Codec
    ( TxBody (..)
    , canonicalJson
    , decodeTxBody
    , encodeTxBodyWithProofs
    , recordMigration
    )
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity
    ( identityFile
    , loadIdentity
    , loadIdentityOrganization
    , saveIdentityWithOrganization
    )
import Infrastructure.Store.KeyEnvelope (KeyEnvelope, decodeKeyEnvelope)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object
    ( currentKeyVersion
    , decodeObject
    , encodeObject
    , objectFiles
    , objectPath
    )
import Infrastructure.Store.StateCache (StateCache (..), readStateCache, writeStateCache)


-- | 読み込んだ Tx：body・'TxDigest'・保存オブジェクトの ID。
data StoredTx = StoredTx {
    stxBody :: TxBody
    , stxDigest :: TxDigest
    , stxObject :: UUID
    }
    deriving stock (Eq, Show)


-- | 読み込んだ正本。
data StoredBook = StoredBook {
    -- @owl.toml@ の帳簿 ID（まだ作られていなければ 'Nothing'）
    storedBookId :: Maybe BookId
    , storedTxs :: Map (Id 'KTx) StoredTx
    -- ^ 正本に含める Tx（Manifest の末端から到達できるものと、その子孫で Manifest の更新の前に中断したもの）
    , storedLineage :: Maybe Lineage
    , storedState :: BookState
    , storedManifest :: Maybe (Manifest, ManifestHash)
    , storedSeen :: Map UUID Word64
    , storedReport :: LoadReport
    , storedKeyEnvelopes :: [KeyEnvelope]
    -- ^ 鍵配布の記録（9.8.3）。署名の検証は使うときに行う
    }
    deriving stock (Eq, Show)


-- | 目録の照合（9.4.2）と巻き戻しの検出（9.4.3）の結果、中断の残骸（9.5.3）。
data LoadReport = LoadReport {
    -- Error：照会はできるが更新を拒否する
    reportProblems :: [IntegrityProblem]
    , reportPending :: [Id 'KTx]
    -- ^ Info：Manifest の更新の前に中断した Tx。次の書込で Manifest に含める
    , reportUnreachable :: [Id 'KTx]
    -- ^ Warning：Manifest の末端から到達できず、その子孫でもない Tx。正本に含めない
    , reportRollback :: Maybe (Word64, Word64)
    -- ^ Warning：自端末の Manifest の番号が、以前に受け入れた番号より小さい（実際・以前）
    , reportLeftovers :: [FilePath]
    -- ^ 中断した書込の一時ファイル。Tx としては存在しない
    , reportSeenLost :: Bool
    -- ^ Warning：受け入れた Manifest の番号の記録（端末ローカル）を読めず、巻き戻しを検出できない
    }
    deriving stock (Eq, Show)


storedTips :: StoredBook -> [Id 'KTx]
storedTips = maybe [] (sort . toList . lineageTips) . storedLineage


-- | 正本の Tx（ヘッダとイベント）。統合の判断（'Application.Command.Merge'）に渡す。
storedHistory :: StoredBook -> [(TxHeader, [DomainEvent])]
storedHistory b = [(bodyHeader (stxBody t), bodyEvents (stxBody t)) | t <- Map.elems (storedTxs b)]


{- | 正本を読み込む。@peer@ は自端末（照合する Manifest の持ち主）。
読めないオブジェクト・Manifest、親の欠落・循環、再生の失敗は拒否する。目録との不一致は 'LoadReport' に入れて返す。
-}
loadBook :: KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBook = loadBookWith True


-- | 状態キャッシュを使わず全件を再生する（@owl check@、9.13.1）。
loadBookFull :: KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookFull = loadBookWith False


loadBookWith :: Bool -> KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookWith useCache keys root peer = guarded do
    identity <- loadIdentity root
    identityOrg <- loadIdentityOrganization root
    files <- objectFiles root
    left <- leftovers root
    case identity of
        Left e -> pure (Left e)
        Right Nothing
            | null files -> pure (Right (emptyStore left))
            | otherwise -> pure (Left (MissingIdentity root))
        Right (Just book) -> do
            case identityOrg of
                Left e -> pure (Left e)
                Right org -> loadWithOrg book org files left
    where
        loadWithOrg book identityOrg files left = do
            decoded <- traverse (readObject book) files
            manifest <- loadManifest keys root book peer
            seen <- loadSeen root
            dek <- dataKey book
            cached <- case (useCache, dek) of
                (True, Just key) -> readStateCache key root
                _ -> pure Nothing
            let
                assembled = do
                    objects <- sequenceA decoded
                    table <- foldM collect Map.empty [tx | Left tx <- objects]
                    own <- manifest
                    stored <- assemble cached peer book table own (fromMaybe Map.empty seen) left
                    case (identityOrg, membershipOrganization (bookMembership (storedState stored))) of
                        (Just org, Just actual)
                            | actual /= org ->
                                Left (Unreadable (identityFile root) "組織 ID が Membership と一致しない")
                        _ ->
                            pure
                                stored {
                                    storedReport = (storedReport stored) {reportSeenLost = isNothing seen}
                                    , storedKeyEnvelopes = [e | Right e <- objects]
                                    }
            case (assembled, dek) of
                (Right stored, Just key)
                    | not (Map.null (storedTxs stored))
                    , maybe True ((/= Map.keysSet (storedTxs stored)) . cacheTxs) cached -> do
                        writeStateCache
                            key
                            root
                            ( StateCache
                                ( Set.fromList
                                    [ stxDigest t
                                    | t <- Map.elems (storedTxs stored)
                                    , txId (bodyHeader (stxBody t)) `elem` storedTips stored
                                    ]
                                )
                                (Map.keysSet (storedTxs stored))
                                (storedState stored)
                            )
                        pure (Right stored)
                _ -> pure assembled
        dataKey (Id repo) =
            currentKeyVersion keys repo peer >>= \case
                Left _ -> pure Nothing
                Right v -> either (const Nothing) id <$> readKey keys repo peer (DataKey v)
        emptyStore left =
            StoredBook
                Nothing
                Map.empty
                Nothing
                emptyBookState
                Nothing
                Map.empty
                (LoadReport [] [] [] Nothing left False)
                []
        readObject book (named, file) = do
            bytes <- readStrict file
            case Aeson.eitherDecodeStrict bytes of
                -- KeyEnvelope は DEK で暗号化しない（9.8.3）。署名の検証は使うときに行う
                Right value
                    | Right envelope <- decodeKeyEnvelope value ->
                        pure (Right (Right envelope))
                _ -> fmap (fmap Left) (readTx book named file bytes)
        readTx book named file bytes = do
            decoded <- decodeObject keys peer book named bytes
            pure case named of
                Nothing -> Left (Unreadable file "ファイル名がオブジェクトの ID でない")
                Just objectId -> first (Unreadable file) do
                    (kind, body) <- decoded
                    when (kind /= "Tx") (Left ("Tx でない：" <> T.unpack kind))
                    tx <- decodeTxBody body
                    let
                        header = bodyHeader tx
                    when (txBook header /= book) (Left "他の帳簿の Tx")
                    -- 復号した値を再び正規化して、元の表現と一致することを確かめる（9.2.3）
                    encoded <-
                        first
                            (const "親の参照が欠けている")
                            ( encodeTxBodyWithProofs
                                (`Map.lookup` bodyParents tx)
                                (bodyPeer tx)
                                (bodyEpoch tx)
                                header
                                (bodyEvents tx)
                                (bodyCredentialProofs tx)
                            )
                    when (recordMigration (bodyMigratedFrom tx) encoded /= body) (Left "正規化されていない表現")
                    pure (StoredTx tx (sha256 (LBS.toStrict (canonicalJson body))) objectId)
        -- 同じ Tx ID：内容が同じなら重複として一つに、違えば Equivocation（9.3.4）
        collect table tx = case Map.lookup key table of
            Nothing -> Right (Map.insert key tx table)
            Just existing
                | stxDigest existing == stxDigest tx -> Right table
                | otherwise -> Left (Equivocation key)
            where
                key = txId (bodyHeader (stxBody tx))


-- | 目録の照合・親の 'TxDigest' の照合・線形化・再生（純粋）。
assemble
    :: Maybe StateCache
    -> UUID
    -> BookId
    -> Map (Id 'KTx) StoredTx
    -> Maybe (Manifest, ManifestHash)
    -> Map UUID Word64
    -> [FilePath]
    -> Either StoreError StoredBook
assemble cached peer book table own seen left = do
    let
        tips = maybe Map.empty (manifestTips . fst) own
        tipProblems =
            [ problem
            | (t, d) <- Map.toList tips
            , problem <- case Map.lookup t table of
                Nothing -> [TipMissing t]
                Just stored -> [TipDigestMismatch t | stxDigest stored /= d]
            ]
        covered = ancestors table (Map.keysSet tips)
        countProblems =
            [ CountMismatch expected (Set.size covered)
            | Just (m, _) <- [own]
            , let
                expected = manifestTxCount m
            , expected /= Set.size covered
            ]
        -- 末端が欠けていれば、その親は分からない。照会のため、最初の Tx からつながるものをすべて読む（更新は拒否する）
        tipMissing = any (`Map.notMember` table) (Map.keys tips)
        pending =
            descendants
                table
                (Map.keysSet tips `Set.intersection` Map.keysSet table)
                covered
                (null own || tipMissing)
        canonical = Map.restrictKeys table (covered <> pending)
        unreachable = Map.keys (Map.withoutKeys table (covered <> pending))
        parentProblems =
            [ ParentDigestMismatch (key t) p
            | t <- Map.elems canonical
            , (p, d) <- Map.toList (bodyParents (stxBody t))
            , Just parent <- [Map.lookup p table]
            , stxDigest parent /= d
            ]
        key = txId . bodyHeader . stxBody
        ownSeq = maybe 0 (manifestSeq . fst) own
        rollback = case Map.lookup peer seen of
            Just before | ownSeq < before -> Just (ownSeq, before)
            _ -> Nothing
        report =
            LoadReport
                (tipProblems <> countProblems <> parentProblems)
                (Set.toAscList pending)
                unreachable
                rollback
                left
                False
    if Map.null canonical
        then pure (StoredBook (Just book) canonical Nothing emptyBookState own seen report [])
        else do
            let
                headers = map (bodyHeader . stxBody) (Map.elems canonical)
            lineage <- first StoreLineage (linearize headers)
            let
                excluded =
                    Set.fromList
                        [ i
                        | h <- lineageOrder lineage
                        , Resolves _ _ xs _ <- [txLink h]
                        , i <- xs
                        ]
                replay state h
                    | txId h `Set.member` excluded = Right (recordExcludedTransaction h state)
                    | otherwise = case Map.lookup (txId h) canonical of
                        Nothing -> replayTransaction h [] state
                        Just stored -> do
                            ancestor <- ancestorState state h
                            validateMembershipTx ancestor (stxBody stored)
                            validateActorForLoad ancestor (stxBody stored)
                            replayTransaction h (bodyEvents (stxBody stored)) state
                -- 分岐していないときは再生中の状態がそのまま祖先。
                -- 分岐しているときは、親からたどれる Tx だけを再生し直す
                -- （別の系列の利用者の変更で判定しないため）。
                ancestorState state h
                    | not (isDiverged lineage) = Right state
                    | otherwise =
                        replayHistory
                            [ (ancestorHeader, eventsOf ancestorHeader)
                            | ancestorHeader <- lineageOrder lineage
                            , txId ancestorHeader `Set.member` ancestorsOf h
                            ]
                ancestorsOf h = go Set.empty (txParents (txLink h))
                    where
                        go visited [] = visited
                        go visited (t : rest)
                            | t `Set.member` visited = go visited rest
                            | otherwise = case Map.lookup t canonical of
                                Nothing -> go (Set.insert t visited) rest
                                Just stored ->
                                    go
                                        (Set.insert t visited)
                                        (txParents (txLink (bodyHeader (stxBody stored))) <> rest)
                eventsOf h = maybe [] (bodyEvents . stxBody) (Map.lookup (txId h) canonical)
            let
                order = lineageOrder lineage
                prefix = case cached of
                    Just cache
                        | Set.null (cacheTxs cache `Set.intersection` excluded)
                        , let
                            taken = takeWhile (\h -> txId h `Set.member` cacheTxs cache) order
                        , Set.fromList (map txId taken) == cacheTxs cache ->
                            (cacheState cache, drop (length taken) order)
                    _ -> (emptyBookState, order)
            state <- first StoreReplay (uncurry (foldM replay) prefix)
            pure (StoredBook (Just book) canonical (Just lineage) state own seen report [])


{- | 本人確認を祖先の登録簿で確かめる（6.25.4）。

正本に既にある Tx でも、承認の改変・移し替え・停止後の承認は読込で拒否する。
-}
validateActorForLoad :: BookState -> TxBody -> Either TransactionError ()
validateActorForLoad state body =
    case encodeTxBodyWithProofs
        (`Map.lookup` bodyParents body)
        (bodyPeer body)
        (bodyEpoch body)
        (bodyHeader body)
        (bodyEvents body)
        (bodyCredentialProofs body) of
        Left _ -> Left ActorTxRejected
        Right value ->
            either (const (Left ActorTxRejected)) Right (validateActorTx state value body)


{- | Membership のイベントの作者を確かめる（6.22.3、FR-MEM-005）。
変更は、その Tx の Epoch で ManageMembership を持っていた端末の署名でなければならない。
署名そのものは Envelope の検証で確かめている。組織の作成は最初の Tx にだけ現れる。
-}
validateMembershipTx :: BookState -> TxBody -> Either TransactionError ()
validateMembershipTx state body = traverse_ checkEvent (bodyEvents body)
    where
        membership = bookMembership state
        author = Id (bodyPeer body)
        epoch = bodyEpoch body
        checkEvent = \case
            MembershipEvent event -> case event of
                OrganizationCreated {}
                    | membershipOrganization membership == Nothing -> Right ()
                    | otherwise -> Left (MembershipTxRejected)
                OwnerRecovered peer signing exchange signature
                    | verifyOwnerRecovery membership peer signing exchange signature -> Right ()
                    | otherwise -> Left (MembershipTxRejected)
                DataKeyRotated _
                    | epoch <= membershipEpoch membership
                    , Just _ <- validAt author epoch membership ->
                        Right ()
                    | otherwise -> Left (MembershipTxRejected)
                _
                    | epoch <= membershipEpoch membership
                    , hasPermissionAt author ManageMembership epoch membership ->
                        Right ()
                    | otherwise ->
                        Left (MembershipTxRejected)
            _ -> Right ()
        traverse_ f = foldr (\x acc -> f x >> acc) (Right ())


-- | 末端から親をたどって到達できる Tx（表にない親はたどらない）。
ancestors :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx)
ancestors table = go Set.empty . toList
    where
        go seen = \case
            [] -> seen
            t : rest
                | t `Set.member` seen -> go seen rest
                | Just stored <- Map.lookup t table ->
                    go (Set.insert t seen) (Map.keys (bodyParents (stxBody stored)) <> rest)
                | otherwise -> go seen rest


{- | Manifest の末端の子孫で、まだ Manifest に含まれていない Tx（9.4.2 の Info）。
親がすべて末端か、既に子孫と分かった Tx であるものを、末端から子の向きにたどる。
Manifest がなければ（最初の書込の前に中断した、別の端末から複製した帳簿）、最初の Tx から始める。
-}
descendants :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx) -> Bool -> Set (Id 'KTx)
descendants table tips covered noManifest = go Set.empty (concatMap childrenOf (toList tips) <> roots)
    where
        children =
            Map.fromListWith
                (<>)
                [(p, [t]) | (t, s) <- Map.toList table, p <- Map.keys (bodyParents (stxBody s))]
        childrenOf t = Map.findWithDefault [] t children
        roots = [t | noManifest, (t, s) <- Map.toList table, Map.null (bodyParents (stxBody s))]
        go found = \case
            [] -> found
            t : rest
                | t `Set.member` found || t `Set.member` covered -> go found rest
                | Just s <- Map.lookup t table
                , all (\p -> p `Set.member` tips || p `Set.member` found) (Map.keys (bodyParents (stxBody s))) ->
                    go (Set.insert t found) (childrenOf t <> rest)
                | otherwise -> go found rest


{- | Tx を一つ追記する。@expected@ は判断に使った状態の末端（帳簿の最初の Tx なら空、統合 Tx なら各系列の末端）。
新しい Manifest の seq と、確定した Tx の TxDigest を返す。
-}
appendTx
    :: KeyStore
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError (Word64, TxDigest))
appendTx keys root peer expected header events =
    appendTxWithProofs keys root peer expected header events []


-- | 所有の証明（6.25.2）を伴う Tx を追記する。
appendTxWithProofs
    :: KeyStore
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (Word64, TxDigest))
appendTxWithProofs keys = appendMigratedTx keys Nothing


appendMigratedTx
    :: KeyStore
    -> Maybe TxDigest
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (Word64, TxDigest))
appendMigratedTx keys origin root peer expected header events proofs = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right current
            | Just repository <- storedBookId current
            , repository /= txBook header ->
                pure (Left (StoreFailed RepositoryMismatch))
            | not (null (reportProblems (storedReport current))) ->
                pure (Left (Unhealthy (reportProblems (storedReport current))))
            | storedTips current /= sort expected -> pure (Left (Stale (sort expected) (storedTips current)))
            | txId header `Map.member` storedTxs current -> pure (Left (AlreadyStored (txId header)))
            | otherwise -> do
                let
                    digestOf t = stxDigest <$> Map.lookup t (storedTxs current)
                    epochBefore = membershipEpoch (bookMembership (storedState current))
                    epochAfter =
                        membershipEpoch
                            ( bookMembership
                                ( recordTransaction
                                    header
                                    (foldl' applyEvent (storedState current) events)
                                )
                            )
                case encodeTxBodyWithProofs digestOf peer epochBefore header events proofs of
                    Left missing -> pure (Left (Stale (sort expected) [missing]))
                    Right originalBody -> do
                        ids <- newIdSupply
                        let
                            body = recordMigration origin originalBody
                            book = txBook header
                            objectId = ids 0
                            final = objectPath root objectId
                            digest = sha256 (LBS.toStrict (canonicalJson body))
                            parents = Set.fromList (txParents (txLink header))
                            tips =
                                Map.insert (txId header) digest $
                                    Map.fromList
                                        [ (t, stxDigest s)
                                        | t <- storedTips current
                                        , t `Set.notMember` parents
                                        , Just s <- [Map.lookup t (storedTxs current)]
                                        ]
                            before = maybe 0 (manifestSeq . fst) (storedManifest current)
                            next = max before (Map.findWithDefault 0 peer (storedSeen current)) + 1
                            manifest =
                                Manifest
                                    peer
                                    epochAfter
                                    next
                                    (snd <$> storedManifest current)
                                    tips
                                    (Map.size (storedTxs current) + 1)
                                    (txRecordedAt header)
                        sealed <- encodeObject keys peer objectId book "Tx" body >>= either fail pure
                        sealedManifest <- sealManifest keys book (ids 1) manifest >>= either fail pure
                        when (Map.null (storedTxs current) && null (reportUnreachable (storedReport current))) $
                            saveIdentityWithOrganization
                                root
                                book
                                ( case [org | MembershipEvent (OrganizationCreated org _ _ _ _) <- events] of
                                    org : _ -> Just org
                                    [] -> Nothing
                                )
                        writeDurably root False final sealed
                        writeDurably root True (manifestPath root peer) sealedManifest
                        saveSeen root (Map.insert peer next (storedSeen current))
                        pure (Right (next, digest))
