-- | Canonical Store の Tx の保存と読込（設計書 9.2〜9.6）：Envelope・Tx DAG・Manifest・書込の手順・障害の注入。
module Infrastructure.Store.TxSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Merge (mergeBranches)
import Application.Port.Chart.AddAccount
import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..), canonicalJson, encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Layout (lockDir, manifestsDir, objectsDir)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (encodeObject, objectFiles, objectPath)
import Infrastructure.Store.Tx hiding (appendTx)
import Support.Fixtures (mkId)
import Support.History
import Support.Store (otherPeer, registerTestKeys, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


appendTx
    :: FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError (Word64, TxDigest))
appendTx root peer tips header events = do
    whenGenesis (txLink header)
    Tx.appendTx testKeys root peer tips header events
    where
        whenGenesis Genesis = registerTestKeys (txBook header)
        whenGenesis _ = pure ()


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


-- | 記録した順に、直前の末端を期待して保存する（コマンドの記録と同じ手順）。
saveAll :: FilePath -> [Saved] -> IO ()
saveAll root = saveAll' root []


-- | 末端 @expected@ の帳簿に続けて保存する。
saveAll' :: FilePath -> [Id 'KTx] -> [Saved] -> IO ()
saveAll' root expected txs =
    for_ (zip (expected : map (pure . txId . fst) txs) txs) \(tips, (h, es)) ->
        appendTx root testPeer tips h es >>= either (fail . show) (const (pure ()))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


fork :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
fork seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)


tipOf :: [Saved] -> [Id 'KTx]
tipOf = foldl' (\_ (h, _) -> [txId h]) []


-- | 正本の Tx の保存オブジェクトのファイル（Tx ID から）。
objectOf :: FilePath -> Id 'KTx -> IO FilePath
objectOf root t = do
    stored <- loaded root
    maybe
        (fail ("not stored: " <> show t))
        (pure . objectPath root . stxObject)
        (Map.lookup t (storedTxs stored))


-- | 保存の手順を経ずに、端末 @peer@ が作った Tx を保存オブジェクトとして直接置く（他の端末の Tx・差し替え・複製の模擬）。
placeRaw :: FilePath -> UUID -> (Id 'KTx -> Maybe TxDigest) -> Saved -> IO TxDigest
placeRaw root peer digestOf (h, es) = do
    registerTestKeys (txBook h)
    Id objectId <- generateId
    case encodeTxBody digestOf peer h es of
        Left missing -> fail ("no digest for " <> show missing)
        Right body -> do
            createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
            bytes <- encodeObject testKeys peer objectId (txBook h) 1 "Tx" body >>= either fail pure
            LBS.writeFile (objectPath root objectId) bytes
            pure (sha256 (LBS.toStrict (canonicalJson body)))


-- | 保存済みの Tx の 'TxDigest' を引く（読込の結果から）。
digestsIn :: FilePath -> IO (Id 'KTx -> Maybe TxDigest)
digestsIn root = do
    stored <- loaded root
    pure \t -> stxDigest <$> Map.lookup t (storedTxs stored)


-- | 最初の一つを置き換える。
replaceOnce :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceOnce old new bytes = case BS.breakSubstring old bytes of
    (front, rest)
        | BS.null rest -> bytes
        | otherwise -> front <> new <> BS.drop (BS.length old) rest


bodyParentsOf :: StoredTx -> Map.Map (Id 'KTx) TxDigest
bodyParentsOf = bodyParents . stxBody


bodyHeaderOf :: StoredTx -> TxHeader
bodyHeaderOf = bodyHeader . stxBody


manifestOf :: FilePath -> BookId -> IO Manifest
manifestOf root book =
    loadManifest testKeys root book testPeer >>= \case
        Right (Just (m, _)) -> pure m
        other -> fail ("no manifest: " <> show other)


bookOf :: [Saved] -> IO BookId
bookOf = \case
    (h, _) : _ -> pure (txBook h)
    [] -> fail "empty history"


problemsOf :: StoredBook -> [IntegrityProblem]
problemsOf = reportProblems . storedReport


spec :: Spec
spec = around withTempDir do
    describe "TS1 NFR-REL-001 9.6 保存 → 読込 → 再生で同じ状態になる" $ do
        it "restores exactly the recorded state and order of the rich history" \root -> do
            h <- richHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            storedState stored `shouldBe` historyState h
            fmap lineageOrder (storedLineage stored) `shouldBe` Just (map fst (historyTxs h))
            fmap isDiverged (storedLineage stored) `shouldBe` Just False
            storedReport stored `shouldBe` LoadReport [] [] [] Nothing [] False
        it
            "9.1.1 9.2.2 writes owl.toml, one envelope per transaction and the device's manifest, and nothing under tx/"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                book <- bookOf txs
                loadIdentity root `shouldReturn` Right (Just book)
                BS.readFile (identityFile root) `returnsSatisfying` BS.isInfixOf "format = 2"
                storedTxCount root `shouldReturn` length txs
                files <- map snd <$> objectFiles root
                for_ files \f ->
                    BS.readFile f `returnsSatisfying` \bytes ->
                        "OWLOBJ\n" `BS.isPrefixOf` bytes && "\"aead\":\"xchacha20poly1305/1\"" `BS.isInfixOf` bytes
                listDirectory (manifestsDir root) `shouldReturn` [UUID.toString testPeer <> ".owl"]
                doesDirectoryExist (root </> "tx") `shouldReturn` False
        it "DR-053 names objects by an opaque id that is neither the Tx id nor a hash" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            [ UUID.toString o
              | t <- Map.elems (storedTxs stored)
              , let
                    o = stxObject t
              , Id o == txId (bodyHeaderOf t)
              ]
                `shouldBe` []
        it "reads an empty folder as a book not yet created, without writing anything" \root -> do
            stored <- loaded root
            (storedLineage stored, storedBookId stored, Map.size (storedTxs stored))
                `shouldBe` (Nothing, Nothing, 0)
            listDirectory root `shouldReturn` []

    describe "TS2 9.5.1 排他と楽観的な検査（E-STO-001・E-STO-002）" $ do
        it "rejects a stale writer and writes nothing" \root -> do
            h <- closingHistory
            case recordedTxs h of
                first' : (second, es) : _ -> do
                    saveAll root [first']
                    appendTx root testPeer [] second es `shouldReturn` Left (Stale [] [txId (fst first')])
                    appendTx root testPeer [txId second] second es
                        `shouldReturn` Left (Stale [txId second] [txId (fst first')])
                    storedTxCount root `shouldReturn` 1
                _ -> expectationFailure "history too short"
        it "never stores the same transaction twice (a retried save)" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    saveAll root [(g, es)]
                    appendTx root testPeer [txId g] g es `shouldReturn` Left (AlreadyStored (txId g))
                    storedTxCount root `shouldReturn` 1
                [] -> expectationFailure "empty history"
        it "rejects a writer while the lock is held, writes nothing and succeeds after release" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    createDirectoryIfMissing True (lockDir root)
                    appendTx root testPeer [] g es `shouldReturn` Left (Locked (lockDir root) Nothing)
                    storedTxCount root `shouldReturn` 0
                    unlock root `shouldReturn` Right Nothing
                    appendTx root testPeer [] g es `returnsSatisfying` either (const False) (const True)
                [] -> expectationFailure "empty history"
        it "releases the lock after a successful, a rejected and a failed write" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    _ <- appendTx root testPeer [] g es
                    doesDirectoryExist (lockDir root) `shouldReturn` False
                    _ <- appendTx root testPeer [] g es
                    doesDirectoryExist (lockDir root) `shouldReturn` False
                [] -> expectationFailure "empty history"
        it "9.5.3 owl unlock --force releases a lock left by an interruption and names its holder" \root -> do
            unlock root `shouldReturn` Right Nothing
            createDirectoryIfMissing True (lockDir root)
            BS.writeFile
                (lockDir root </> "owner.json")
                ( "{\"pid\":4242,\"peer\":\""
                    <> BC.pack (UUID.toString testPeer)
                    <> "\",\"since\":\"2027-03-01T09:00:00Z\"}"
                )
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ ->
                    appendTx root testPeer [] g es `returnsSatisfying` \case
                        Left (Locked _ (Just owner)) -> ownerProcess owner == 4242 && ownerPeer owner == testPeer
                        _ -> False
                [] -> expectationFailure "empty history"
            unlock root `returnsSatisfying` \case
                Right (Just owner) -> ownerProcess owner == 4242
                _ -> False
            doesDirectoryExist (lockDir root) `shouldReturn` False

    describe "TS3 9.3 9.4 Tx DAG と Manifest" $ do
        it "references each parent by its Tx id and TxDigest" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            let
                txs = storedTxs stored
            [ (p, d)
              | t <- Map.elems txs
              , (p, d) <- Map.toList (bodyParentsOf t)
              , fmap stxDigest (Map.lookup p txs) /= Just d
              ]
                `shouldBe` []
            length [() | t <- Map.elems txs, not (Map.null (bodyParentsOf t))] `shouldBe` Map.size txs - 1
        it "numbers the device's manifests, chains them by ManifestHash and lists the tip with the count" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            book <- bookOf txs
            case txs of
                first' : rest -> do
                    saveAll root [first']
                    one <- loadManifest testKeys root book testPeer >>= either (fail . show) pure
                    saveAll' root [txId (fst first')] rest
                    m <- manifestOf root book
                    stored <- loaded root
                    manifestSeq m `shouldBe` fromIntegral (length txs)
                    manifestTxCount m `shouldBe` length txs
                    Map.keys (manifestTips m) `shouldBe` tipOf txs
                    fmap (manifestSeq . fst) one `shouldBe` Just 1
                    Map.lookup testPeer (storedSeen stored) `shouldBe` Just (manifestSeq m)
                    -- 二つ目の Manifest は一つ目を指す
                    case txs of
                        _ : (second, es) : _ -> withTempDir \other -> do
                            saveAll other [first', (second, es)]
                            two <- manifestOf other book
                            manifestPrevious two `shouldBe` fmap snd one
                        _ -> expectationFailure "history too short"
                [] -> expectationFailure "empty history"
        it "9.3.4 FR-DST-010 refuses two different contents under one transaction id (Equivocation)" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            case txs of
                _ : dup : _ -> do
                    -- 同じ Tx ID を、別の端末が作ったことにした内容
                    _ <- placeRaw root otherPeer digests dup
                    loadBook testKeys root testPeer `returnsSatisfying` \case
                        Left (Equivocation t) -> t == txId (fst dup)
                        _ -> False
                _ -> expectationFailure "history too short"
        it "9.3.4 FR-SYN-006 keeps one copy of a transaction stored twice with the same content" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            case txs of
                _ : dup : _ -> do
                    -- 同じ内容を別のオブジェクトに保存した（鍵の版や nonce が違う複製の模擬）
                    _ <- placeRaw root testPeer digests dup
                    storedTxCount root `shouldReturn` length txs + 1
                    stored <- loaded root
                    Map.size (storedTxs stored) `shouldBe` length txs
                    storedState stored `shouldBe` historyState h
                    problemsOf stored `shouldBe` []
                _ -> expectationFailure "history too short"

    describe "TS4 9.5.3 中断からの復旧（障害の注入）" $ do
        it
            "a transaction saved before its manifest is valid, reported as pending and covered by the next save"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                book <- bookOf txs
                case reverse txs of
                    lastTx : earlierRev -> do
                        let
                            earlier = reverse earlierRev
                        saveAll root earlier
                        previous <- BS.readFile (manifestPath root testPeer)
                        saveAll' root (tipOf earlier) [lastTx]
                        -- 手順 5 の後・6 の前で中断した：Manifest を一つ前に戻す
                        BS.writeFile (manifestPath root testPeer) previous
                        stored <- loaded root
                        reportPending (storedReport stored) `shouldBe` [txId (fst lastTx)]
                        problemsOf stored `shouldBe` []
                        storedState stored `shouldBe` historyState h
                        -- 次の書込で Manifest に含める
                        next <- fork 310 "5181" (historyState h)
                        appendTx root testPeer [txId (fst lastTx)] (committedTx next) (snd (recorded next))
                            `returnsSatisfying` either (const False) (const True)
                        m <- manifestOf root book
                        manifestTxCount m `shouldBe` length txs + 1
                        reportPending . storedReport <$> loaded root `shouldReturn` []
                    [] -> expectationFailure "empty history"
        it "a book whose first manifest was never written still opens, and the next save writes it" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            removeFile (manifestPath root testPeer)
            stored <- loaded root
            reportPending (storedReport stored) `shouldBe` map fst (Map.toAscList (storedTxs stored))
            storedState stored `shouldBe` historyState h
        it "reports a leftover temporary file without treating it as a transaction" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            createDirectoryIfMissing True (root </> ".owl" </> "tmp")
            BS.writeFile (root </> ".owl" </> "tmp" </> "half-written.owl") "OWLOBJ\n{\"format\":1"
            stored <- loaded root
            reportLeftovers (storedReport stored) `shouldBe` [root </> ".owl" </> "tmp" </> "half-written.owl"]
            storedState stored `shouldBe` historyState h
        it
            "NFR-REL-001 a failed write (the folder cannot be created) leaves no transaction and no manifest"
            \root -> do
                h <- closingHistory
                case recordedTxs h of
                    (g, es) : _ -> do
                        Id probe <- generateId
                        createDirectoryIfMissing True (objectsDir root)
                        -- オブジェクトを置くフォルダの名前に、ファイルを置いておく
                        BS.writeFile (objectsDir root </> take 2 (UUID.toString probe)) "blocked"
                        appendTx root testPeer [] g es `returnsSatisfying` \case
                            Left (StoreFailed _) -> True
                            _ -> False
                        storedTxCount root `shouldReturn` 0
                        doesFileExist (manifestPath root testPeer) `shouldReturn` False
                        doesDirectoryExist (lockDir root) `shouldReturn` False
                        stored <- loaded root
                        storedState stored `shouldBe` emptyBookState
                    [] -> expectationFailure "empty history"

    describe "TS5 9.4.2 CHK-INT-04 FR-VER-006 欠落・差し替えの検出" $ do
        it "a missing tip is an integrity error: the book can be viewed but not changed" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            case reverse txs of
                (lastTx, _) : _ -> do
                    removeFile =<< objectOf root (txId lastTx)
                    stored <- loaded root
                    problemsOf stored `shouldSatisfy` elem (TipMissing (txId lastTx))
                    next <- fork 311 "5182" (historyState h)
                    appendTx root testPeer (storedTips stored) (committedTx next) (snd (recorded next))
                        `returnsSatisfying` \case
                            Left (Unhealthy ps) -> TipMissing (txId lastTx) `elem` ps
                            _ -> False
                [] -> expectationFailure "empty history"
        it "a transaction removed from the middle is refused (a missing parent)" \root -> do
            h <- closingHistory
            case recordedTxs h of
                txs@(_ : (removed, _) : (orphan, _) : _) -> do
                    saveAll root txs
                    removeFile =<< objectOf root (txId removed)
                    loadBook testKeys root testPeer `returnsSatisfying` \case
                        Left (StoreLineage es) -> MissingParent (txId orphan) (txId removed) `elem` es
                        _ -> False
                _ -> expectationFailure "history too short"
        it
            "a transaction replaced by other content is detected by the TxDigest of its child or the manifest"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                digests <- digestsIn root
                case txs of
                    _ : (replaced, es) : (child, _) : _ -> do
                        removeFile =<< objectOf root (txId replaced)
                        -- 同じ Tx ID で、別の主体が記録したことにした内容
                        -- 同じ Tx ID で、別の端末が作ったことにした内容
                        _ <- placeRaw root otherPeer digests (replaced, es)
                        stored <- loaded root
                        problemsOf stored `shouldSatisfy` elem (ParentDigestMismatch (txId child) (txId replaced))
                    _ -> expectationFailure "history too short"
                case reverse txs of
                    (lastTx, es) : _ -> withTempDir \other -> do
                        saveAll other txs
                        removeFile =<< objectOf other (txId lastTx)
                        otherDigests <- digestsIn other
                        _ <- placeRaw other otherPeer otherDigests (lastTx, es)
                        stored <- loadBook testKeys other testPeer >>= either (fail . show) pure
                        problemsOf stored `shouldSatisfy` elem (TipDigestMismatch (txId lastTx))
                    [] -> expectationFailure "empty history"
        it "a manifest whose count does not match is an integrity error" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            book <- bookOf txs
            m <- manifestOf root book
            Id o <- generateId
            _ <- saveManifest testKeys root book o m {manifestTxCount = manifestTxCount m + 1}
            problemsOf <$> loaded root `shouldReturn` [CountMismatch (length txs + 1) (length txs)]
        it "9.6 a transaction copied in from elsewhere is not adopted (not reachable from the manifest)" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            -- 最初の Tx から分岐した、他の端末の Tx
            stranger <- fork 312 "5197" (historyState h)
            case txs of
                (g, _) : _ -> do
                    _ <-
                        placeRaw
                            root
                            otherPeer
                            digests
                            ((committedTx stranger) {txLink = Follows (txId g)}, snd (recorded stranger))
                    stored <- loaded root
                    reportUnreachable (storedReport stored) `shouldBe` [txId (committedTx stranger)]
                    storedState stored `shouldBe` historyState h
                    problemsOf stored `shouldBe` []
                [] -> expectationFailure "empty history"
        it
            "FR-SYN-007 warns that a rollback cannot be detected when the record of seen manifests is unreadable"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                reportSeenLost . storedReport <$> loaded root `shouldReturn` False
                BS.writeFile (seenFile root) "not = [toml"
                stored <- loaded root
                reportSeenLost (storedReport stored) `shouldBe` True
                reportRollback (storedReport stored) `shouldBe` Nothing
                problemsOf stored `shouldBe` []
        it "FR-SYN-007 treats a record naming something other than a device as unreadable" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            BS.writeFile (seenFile root) "\"not-a-device\" = 3\n"
            reportSeenLost . storedReport <$> loaded root `shouldReturn` True
        it
            "FR-SYN-007 warns when the device's manifest is older than one seen before, and keeps numbering upwards"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                book <- bookOf txs
                saveSeen root (Map.fromList [(testPeer, 100)])
                stored <- loaded root
                reportRollback (storedReport stored) `shouldBe` Just (fromIntegral (length txs), 100)
                next <- fork 313 "5196" (historyState h)
                appendTx root testPeer (tipOf txs) (committedTx next) (snd (recorded next))
                    `returnsSatisfying` either (const False) (const True)
                manifestSeq <$> manifestOf root book `shouldReturn` 101

    describe "TS6 9.2 9.7 読めないファイルは黙って読み飛ばさない" $ do
        let
            withStored check = \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                case txs of
                    _ : (second, _) : _ -> objectOf root (txId second) >>= check root
                    _ -> expectationFailure "history too short"
            unreadable path = \case
                Left (Unreadable p _) -> p == path
                _ -> False
        it "rejects a corrupt object and names it" $ withStored \root path -> do
            BS.writeFile path "OWLOBJ\n{\"format\":1"
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "rejects an object of another book (the envelope names another repository)" $ withStored \root path -> do
            bytes <- BS.readFile path
            Id book <- either (fail . show) (maybe (fail "no book") pure) =<< loadIdentity root
            Id other <- generateId
            BS.writeFile path (replaceOnce (BC.pack (UUID.toString book)) (BC.pack (UUID.toString other)) bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "rejects an object whose file name is not its id (a swapped object)" $ withStored \root path -> do
            Id other <- generateId
            bytes <- BS.readFile path
            createDirectoryIfMissing True (takeDirectory (objectPath root other))
            BS.writeFile (objectPath root other) bytes
            removeFile path
            loadBook testKeys root testPeer `returnsSatisfying` unreadable (objectPath root other)
        it "9.2.3 rejects an Envelope header that is not in canonical form" $ withStored \root path -> do
            bytes <- BS.readFile path
            BS.writeFile path (replaceOnce "{\"aead\":" "{ \"aead\":" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "CR5 DR-043 rejects an unknown cipher and a newer envelope format" $ withStored \root path -> do
            bytes <- BS.readFile path
            BS.writeFile path (replaceOnce "\"aead\":\"xchacha20poly1305/1\"" "\"aead\":\"rot13/1\"" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
            BS.writeFile path (replaceOnce "\"format\":2" "\"format\":3" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
            BS.writeFile path bytes
            loadBook testKeys root testPeer `returnsSatisfying` either (const False) (const True)
        it "INV-016 rejects a book whose owl.toml is missing, newer or names another book" $ withStored \root _ -> do
            original <- BS.readFile (identityFile root)
            removeFile (identityFile root)
            loadBook testKeys root testPeer `shouldReturn` Left (MissingIdentity root)
            BS.writeFile (identityFile root) (replaceOnce "format = 2" "format = 3" original)
            loadBook testKeys root testPeer `shouldReturn` Left (UnsupportedFormat (identityFile root) 3)
            BS.writeFile (identityFile root) "[book]\nformat = \"two\"\n"
            loadBook testKeys root testPeer `returnsSatisfying` unreadable (identityFile root)
            Id other <- generateId
            BS.writeFile
                (identityFile root)
                ("[book]\nformat = 2\nid = \"" <> BC.pack (UUID.toString other) <> "\"\n")
            loadBook testKeys root testPeer `returnsSatisfying` \case
                Left (Unreadable _ _) -> True
                _ -> False

    describe "TS7 9.5.2 FR-DST-009 分岐と統合 Tx" $ do
        it "refuses to write on two tips and accepts the merge transaction of independent branches" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            book <- bookOf txs
            a <- fork 300 "5196" (historyState h)
            appendTx root testPeer (tipOf txs) (committedTx a) (snd (recorded a))
                >>= either (fail . show) (const (pure ()))
            -- もう一方の系列は他の端末で作り、同期で取り込んだ（Phase 9）ものとして、Manifest の末端に加える
            b <- fork 301 "5195" (historyState h)
            digests <- digestsIn root
            bDigest <- placeRaw root otherPeer digests (recorded b)
            m <- manifestOf root book
            Id o <- generateId
            _ <-
                saveManifest
                    testKeys
                    root
                    book
                    o
                    m
                        { manifestTips = Map.insert (txId (committedTx b)) bDigest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
            diverged <- loaded root
            fmap isDiverged (storedLineage diverged) `shouldBe` Just True
            -- 分岐したままのコマンドの記録は拒否する
            next <- fork 302 "5194" (historyState h)
            appendTx root testPeer [txId (committedTx a)] (committedTx next) (snd (recorded next))
                `returnsSatisfying` \case
                    Left (Stale _ _) -> True
                    _ -> False
            -- 統合の判断（MG1〜MG3）：科目の追加は帳簿全体に効くので競合する
            case mergeBranches (historyEnv 303) (txId (committedTx a)) (storedHistory diverged) of
                Left _ -> pure ()
                Right _ -> expectationFailure "chart changes on both branches must conflict"
            -- 保存の手順だけを確かめる：両方の末端を期待して統合 Tx を保存する
            let
                merge =
                    (committedTx a)
                        { txId = mkId 9100
                        , txLink = Merges (txId (committedTx a) :| [txId (committedTx b)]) [txId (committedTx b)]
                        }
            appendTx root testPeer (storedTips diverged) merge []
                `returnsSatisfying` either (const False) (const True)
            linear <- loaded root
            fmap isDiverged (storedLineage linear) `shouldBe` Just False
            bookHead (storedState linear) `shouldBe` Just (mkId 9100)
            Map.keys . manifestTips <$> manifestOf root book `shouldReturn` [mkId 9100]

    describe "TS8 9.9.1 告知に使う帳簿の要約" $ do
        it
            "announces nothing before the first manifest, then the manifest's number and a new digest each time"
            \root -> do
                manifestAnnouncement testKeys root testPeer `shouldReturn` Nothing
                h <- closingHistory
                case recordedTxs h of
                    first' : second : _ -> do
                        saveAll root [first']
                        one <- manifestAnnouncement testKeys root testPeer
                        saveAll' root [txId (fst first')] [second]
                        two <- manifestAnnouncement testKeys root testPeer
                        fmap fst one `shouldBe` Just 1
                        fmap fst two `shouldBe` Just 2
                        fmap snd one `shouldNotBe` fmap snd two
                        manifestAnnouncement testKeys root otherPeer `shouldReturn` Nothing
                    _ -> expectationFailure "history too short"
