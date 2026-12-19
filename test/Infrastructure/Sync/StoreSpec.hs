-- | 同期の Quarantine・昇格・統合・競合解決（設計書 9.11、AC-085〜AC-088）。
module Infrastructure.Sync.StoreSpec (spec) where

import Control.Monad (forM, forM_, void)
import Data.Aeson (Value (..), object, (.=))
import Data.Bits (xor)
import Data.Foldable (toList)
import Data.List (elemIndex, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec
import Test.QuickCheck
    ( checkCoverage
    , chooseInt
    , cover
    , elements
    , forAll
    , generate
    , ioProperty
    , isSuccess
    , maxSuccess
    , quickCheckWithResult
    , shuffle
    , stdArgs
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book hiding (createBook)
import Domain.Event (DomainEvent)
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Digest (TxDigest, sha256, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (canonicalJson, encodeTxBody, toStored)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest, saveManifest)
import Infrastructure.Store.Object (encodeObject, objectPath)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook, storedTips)
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, purchaseContent)
import Support.Fixtures (mkId)
import Support.History (History (..), closingHistory, commit, historyEnv, recording)
import Support.Store (otherPeer, registerTestKeys, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


append :: FilePath -> [Id 'KTx] -> Saved -> IO ()
append root tips (h, es) = do
    case txLink h of
        Genesis -> registerTestKeys (txBook h)
        _ -> pure ()
    Tx.appendTx testKeys root testPeer tips h es >>= either (fail . show) (const (pure ()))


saveAll :: FilePath -> [Saved] -> IO ()
saveAll root txs =
    forM_ (zip ([] : map (pure . txId . fst) txs) txs) (uncurry (append root))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


forkFact :: Word64 -> Text -> BookState -> IO (Committed RecordFactResponse)
forkFact seed description s =
    either
        (fail . show)
        pure
        ( recordFact
            (historyEnv seed)
            s
            (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")
        )


forkAccount :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
forkAccount seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


-- | 他の端末が作った Tx を保存オブジェクトとして直接置き、Manifest の末端に加える。
placeBranch :: FilePath -> Saved -> IO ()
placeBranch root (h, es) = do
    registerTestKeys (txBook h)
    stored <- loaded root
    let
        digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
    Id objectId <- generateId
    body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) h es)
    createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
    bytes <- encodeObject testKeys otherPeer objectId (txBook h) "Tx" body >>= either fail pure
    LBS.writeFile (objectPath root objectId) bytes
    let
        digest = sha256 (LBS.toStrict (canonicalJson body))
    case storedManifest stored of
        Just (m, _) -> do
            Id o <- generateId
            void $
                saveManifest
                    testKeys
                    root
                    (txBook h)
                    o
                    m {
                        manifestTips = Map.insert (txId h) digest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
        Nothing -> fail "no manifest"


divergedFacts :: FilePath -> IO (Id 'KTx, Id 'KTx)
divergedFacts root = do
    h <- closingHistory
    let
        txs = recordedTxs h
    saveAll root txs
    a <- forkFact 400 "端末Aの記録" (historyState h)
    append root [txId (fst (last txs))] (recorded a)
    b <- forkFact 401 "端末Bの記録" (historyState h)
    placeBranch root (recorded b)
    pure (txId (committedTx a), txId (committedTx b))


-- | P-18・P-19 用の小さい履歴：帳簿の作成と事実 4 件（親子が一列につながる）。
smallHistory :: IO History
smallHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    forM_ [1 :: Int .. 4] \n ->
        commit r ("record fact " <> show n) \e s ->
            recordFact
                e
                s
                ( RecordFactRequest
                    Nothing
                    purchaseContent {fcDescription = "事実" <> T.pack (show n)}
                    AsConfirmed
                    "手入力"
                )


-- | 正本の同一性：Tx の集合と digest・末端・再生した状態（オブジェクト ID は含めない）。
canonicalOf :: StoredBook -> (Map.Map (Id 'KTx) TxDigest, [Id 'KTx], BookState)
canonicalOf stored =
    ( Map.map stxDigest (storedTxs stored)
    , storedTips stored
    , storedState stored
    )


spec :: Spec
spec = around withTempDir do
    describe "P-18 FR-SYN-006 FR-SYN-004 受信の順序と重複によらない昇格" do
        it "promotes the same object set to the same canonical store in any order with duplicates" \root -> do
            h <- smallHistory
            let
                txs = recordedTxs h
            saveAll root txs
            source <- loaded root
            inventory <- syncInventory root
            length inventory `shouldBe` length txs
            let
                objectOfTx = Map.map stxObject (storedTxs source)
                -- 親より先に届いた Tx があるか（順序の乱れの確認）
                childBeforeParent order =
                    or
                        [ indexOf child < indexOf parentOid
                        | (header, _) <- txs
                        , parent <- txParents (txLink header)
                        , Just child <- [Map.lookup (txId header) objectOfTx]
                        , Just parentObject <- [Map.lookup parent objectOfTx]
                        , let
                            indexOf oid = fromMaybe maxBound (elemIndex oid order)
                            parentOid = parentObject
                        ]
                receiveAll recipient order duplicates = do
                    saveAll recipient (take 1 txs)
                    let
                        deliveries =
                            concatMap
                                (\(oid, dup) -> oid : [oid | dup])
                                (zip order duplicates)
                                -- 末尾でもう一度まとめて再送する（Anti-Entropy の再照合）
                                <> reverse order
                    promotions <- forM deliveries \objectId -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys recipient testPeer otherPeer objectId bytes
                            >>= either (fail . show) pure
                    quarantine <- listQuarantine recipient
                    book <- loaded recipient
                    pure (sum (map promotedCount promotions), quarantine, canonicalOf book)
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 25} $
                    checkCoverage $
                        forAll (vectorOf (length inventory) (elements [False, True])) \duplicates ->
                            ioProperty do
                                orderA <- generate (shuffle inventory)
                                orderB <- generate (shuffle inventory)
                                Id nameA <- generateId
                                Id nameB <- generateId
                                (promotedA, quarantineA, canonicalA) <-
                                    receiveAll (root </> ("a-" <> UUID.toString nameA)) orderA duplicates
                                (promotedB, quarantineB, canonicalB) <-
                                    receiveAll (root </> ("b-" <> UUID.toString nameB)) orderB (reverse duplicates)
                                pure
                                    $ cover 50 (or duplicates) "with duplicates"
                                    $ cover 50 (childBeforeParent orderA || childBeforeParent orderB) "child before parent"
                                    $ cover 20 (orderA /= sort orderA) "shuffled order"
                                    $ (canonicalA === canonicalOf source)
                                        .&&. (canonicalB === canonicalOf source)
                                        .&&. (quarantineA === [])
                                        .&&. (quarantineB === [])
                                        -- 重複・再送を何度受けても、昇格は新しい Tx の数だけ
                                        .&&. (promotedA === length txs - 1)
                                        .&&. (promotedB === length txs - 1)
            result `shouldSatisfy` isSuccess

    describe "P-19 FR-SYN-005 NFR-SEC-014 Quarantine の検証" do
        it "promotes exactly the valid objects and quarantines every one-point corruption" \root -> do
            h <- smallHistory
            let
                txs = take 3 (recordedTxs h)
                base = init txs
                (candidateHeader, candidateEvents) = last txs
                book = txBook candidateHeader
            saveAll root txs
            source <- loaded root
            let
                digestOf t = stxDigest <$> Map.lookup t (storedTxs source)
                bodyFor peer epoch header events =
                    either (fail . show) pure (encodeTxBody digestOf peer epoch header events)
                sealAs signer oid kind body =
                    encodeObject testKeys signer oid book kind body >>= either fail pure
                attestationBody author epoch =
                    object
                        [ "format" .= (1 :: Int)
                        , "peer" .= toStored author
                        , "epoch" .= toStored epoch
                        , "mergeTx" .= toStored (txId candidateHeader)
                        , "rule" .= ("owl-merge/1" :: Text)
                        ]
                -- カテゴリごとの期待：昇格するか、Quarantine の理由
                expected = \case
                    0 -> Nothing
                    1 -> Just Malformed
                    3 -> Just ForeignRepository
                    4 -> Just ForeignRepository
                    5 -> Just InvalidSignature
                    6 -> Just AwaitingMembership
                    7 -> Just AwaitingKey
                    8 -> Just AwaitingParent
                    9 -> Just DagViolation
                    10 -> Just NonCanonical
                    11 -> Just SchemaViolation
                    12 -> Just EquivocationReason
                    13 -> Nothing
                    14 -> Just InvalidSignature
                    15 -> Just InvalidSignature
                    _ -> Just Malformed
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 20} $
                    checkCoverage $
                        forAll (elements [0, 0, 0, 13, 13, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 14, 15 :: Int]) \category ->
                            forAll (chooseInt (0, 100000)) \n -> ioProperty do
                                Id name <- generateId
                                let
                                    recipient = root </> ("q-" <> UUID.toString name)
                                saveAll recipient base
                                canonicalBefore <- canonicalOf <$> loaded recipient
                                Id objectId <- generateId
                                validBody <- bodyFor testPeer (Epoch 1) candidateHeader candidateEvents
                                validBytes <- LBS.toStrict <$> sealAs testPeer objectId "Tx" validBody
                                (receiveId, bytes) <- case category of
                                    1 -> pure (objectId, BS.pack (map (fromIntegral . fromEnum) ("not an envelope " <> show n)))
                                    2 ->
                                        let
                                            (prefix, suffix) = BS.splitAt (n `mod` BS.length validBytes) validBytes
                                        in
                                            pure
                                                ( objectId
                                                , prefix
                                                    <> case BS.uncons suffix of
                                                        Just (byte, rest) -> BS.cons (byte `xor` 1) rest
                                                        Nothing -> suffix
                                                )
                                    3 -> do
                                        let
                                            foreignBook = Id (UUID.fromWords 9 9 9 (fromIntegral n + 1))
                                        registerTestKeys foreignBook
                                        sealed <-
                                            encodeObject testKeys testPeer objectId foreignBook "Tx" validBody
                                                >>= either fail pure
                                        pure (objectId, LBS.toStrict sealed)
                                    4 -> do
                                        Id wrongId <- generateId
                                        pure (wrongId, validBytes)
                                    5 -> (objectId,) . LBS.toStrict <$> sealAs otherPeer objectId "Tx" validBody
                                    6 -> do
                                        body <- bodyFor testPeer (Epoch 99) candidateHeader candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    7 -> do
                                        body <-
                                            bodyFor
                                                (UUID.fromWords 7 7 7 (fromIntegral n + 1))
                                                (Epoch 1)
                                                candidateHeader
                                                candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    8 -> do
                                        let
                                            orphan =
                                                candidateHeader {
                                                    txId = mkId (9000 + n)
                                                    , txLink = Follows (mkId (8000 + n))
                                                    }
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (const (Just (sha256Text "親")))
                                                    testPeer
                                                    (Epoch 1)
                                                    orphan
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    9 -> do
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (\t -> Just (sha256Text (T.pack (show t) <> "改ざん")))
                                                    testPeer
                                                    (Epoch 1)
                                                    candidateHeader
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    10 -> do
                                        let
                                            body = case validBody of
                                                Object fields -> Object (KeyMap.insert "extra" (Number 1) fields)
                                                other -> other
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    11 -> do
                                        let
                                            body = case validBody of
                                                Object fields -> Object (KeyMap.insert "format" (Number 99) fields)
                                                other -> other
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    12 -> do
                                        let
                                            (existingHeader, _) = last base
                                        body <- bodyFor testPeer (Epoch 1) existingHeader []
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    13 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    14 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs otherPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    15 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody UUID.nil (Epoch 1))
                                    _ -> pure (objectId, validBytes)
                                promotion <-
                                    receiveObject testKeys recipient testPeer otherPeer receiveId bytes
                                        >>= either (fail . show) pure
                                items <- listQuarantine recipient
                                canonicalAfter <- canonicalOf <$> loaded recipient
                                attestations <-
                                    if category == 13
                                        then attestationFor testKeys recipient testPeer (txId candidateHeader)
                                        else pure []
                                let
                                    accepted = expected category == Nothing
                                    reasonOk = case (category, map quarantinedReason items) of
                                        -- 任意の 1 ビット反転は、壊れた場所で理由の種類が変わる
                                        (2, [Just _]) -> True
                                        (_, reasons) -> reasons == maybe [] (pure . Just) (expected category)
                                    canonicalOk = case category of
                                        0 -> canonicalAfter == canonicalOf source
                                        13 -> canonicalAfter == canonicalBefore && testPeer `elem` attestations
                                        _ -> canonicalAfter == canonicalBefore
                                pure
                                    $ cover 10 accepted "valid object"
                                    $ cover 50 (not accepted) "corrupted object"
                                    $ cover 5 (category `elem` [6, 7, 8]) "waiting for parent, key or membership"
                                    $ (promotedCount promotion === if accepted then 1 else 0)
                                        .&&. (reasonOk === True)
                                        .&&. (canonicalOk === True)
            result `shouldSatisfy` isSuccess

    describe "AC-088 Anti-Entropy の欠落補完" do
        it "promotes missing objects received out of order and drops duplicates" \root ->
            withTempDir \other -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                saveAll other (take 1 txs)
                inventory <- syncInventory root
                have <- syncInventory other
                let
                    missing = [i | i <- inventory, i `notElem` have]
                missing `shouldSatisfy` (not . null)
                forM_ (reverse missing) \objectId -> do
                    bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                    receiveObject testKeys other testPeer otherPeer objectId bytes
                        >>= either (fail . show) (const (pure ()))
                listQuarantine other `shouldReturn` []
                tipsOther <- storedTips <$> loaded other
                tipsRoot <- storedTips <$> loaded root
                tipsOther `shouldBe` tipsRoot
                -- 同じオブジェクトをもう一度受け取っても重複しない
                case missing of
                    objectId : _ -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys other testPeer otherPeer objectId bytes
                            `shouldReturn` Right (Promotion 0 0 0 Nothing)
                        listQuarantine other `shouldReturn` []
                    [] -> expectationFailure "no missing objects"

    describe "AC-087 Quarantine と検証" do
        it "keeps malformed data out of the canonical store until discarded" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            countBefore <- Map.size . storedTxs <$> loaded root
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId "not an envelope"
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedObject items `shouldBe` [objectId]
            map quarantinedReason items `shouldSatisfy` all (/= Nothing)
            Map.size . storedTxs <$> loaded root `shouldReturn` countBefore
            discardQuarantine root objectId False `shouldReturn` True
            listQuarantine root `shouldReturn` []

        it "rejects an equivocating transaction and keeps the evidence unless forced" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            stored <- loaded root
            let
                (header, _) = last txs
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            -- 同じ Tx ID でイベントを取り除いた、署名の通る別内容
            body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) header [])
            bytes <- encodeObject testKeys otherPeer objectId (txBook header) "Tx" body >>= either fail pure
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just EquivocationReason]
            discardQuarantine root objectId False `shouldReturn` False
            discardQuarantine root objectId True `shouldReturn` True

        it "does not store oversized objects" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId (BS.replicate (17 * 1024 * 1024) 0)
                `shouldReturn` Right (Promotion 0 0 1 Nothing)
            listQuarantine root `shouldReturn` []

        it "rejects a rolled-back manifest" \root -> do
            h <- closingHistory
            case recordedTxs h of
                first' : second : _ -> do
                    saveAll root [first']
                    old <- ownManifestBytes testKeys root testPeer >>= maybe (fail "no manifest") pure
                    append root [txId (fst first')] second
                    receiveManifest testKeys root testPeer testPeer (snd old) `shouldReturn` Right False
                    book <- maybe (fail "no book") pure . storedBookId =<< loaded root
                    manifest <-
                        loadManifest testKeys root book testPeer >>= \case
                            Right (Just (m, _)) -> pure m
                            other -> fail ("manifest: " <> show other)
                    manifestSeq manifest `shouldBe` 2
                _ -> expectationFailure "history too short"

    describe "AC-085 決定論的統合 Tx と Attestation" do
        it "merges diverged branches and records this terminal's attestation" \root -> do
            _ <- divergedFacts root
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))
            mergeIfPossible testKeys root testPeer `shouldReturn` Right Nothing
            tips <- storedTips <$> loaded root
            length tips `shouldBe` 1
            case tips of
                [mergeTx] -> attestationFor testKeys root testPeer mergeTx `shouldReturn` [testPeer]
                _ -> expectationFailure "not merged"

        it "rejects a forged merge transaction that is not the deterministic merge" \root -> do
            (a, b) <- divergedFacts root
            stored <- loaded root
            let
                book = maybe (Id UUID.nil) id (storedBookId stored)
                forged =
                    TxHeader {
                        txBook = book
                        , txId = mkId 9200
                        , txLink = Merges (a :| [b]) [b]
                        , txActor = System "owl-merge/1"
                        , txRecordedAt = UTCTime (fromGregorian 1970 1 1) 0
                        }
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            body <- either (fail . show) pure (encodeTxBody digestOf UUID.nil (Epoch 1) forged [])
            bytes <- encodeObject testKeys testPeer objectId book "Tx" body >>= either fail pure
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just DagViolation]
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))

    describe "AC-086 競合の確認と解決 Tx" do
        it "reports the conflict and resolves it without deleting the excluded branch" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            a <- forkAccount 410 "5196" (historyState h)
            append root [txId (fst (last txs))] (recorded a)
            b <- forkAccount 411 "5195" (historyState h)
            placeBranch root (recorded b)
            conflicts <- syncConflicts testKeys root testPeer >>= either (fail . show) pure
            conflicts `shouldSatisfy` maybe False (const True)
            resolveConflict testKeys root testPeer (declaredUser "owner") (txId (committedTx a)) "科目表の変更を残す"
                `shouldReturn` Right (Right ())
            stored <- loaded root
            length (storedTips stored) `shouldBe` 1
            -- 除外した系列の Tx は正本に残る
            Map.member (txId (committedTx b)) (storedTxs stored) `shouldBe` True
            syncConflicts testKeys root testPeer `shouldReturn` Right Nothing
