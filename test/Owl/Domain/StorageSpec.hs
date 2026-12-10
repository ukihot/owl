-- | 証憑の保存先と所在（設計書 6.21, FR-STG-001〜006, ST1〜ST6, AC-074）。
module Owl.Domain.StorageSpec (spec) where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, secondsToDiffTime)
import Test.Hspec

import Data.Set qualified as Set

import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Domain.Shared.Digest (ContentHash, sha256Text)
import Owl.Domain.Shared.Id (Id)
import Owl.Domain.Storage
import Support.Fixtures (day, mkId, reason)


evidence, other :: Id k
evidence = mkId 1
other = mkId 2


artifact :: Id k
artifact = mkId 50


original, wrong :: ContentHash
original = sha256Text "原本"
wrong = sha256Text "別の内容"


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


later :: Int -> UTCTime
later n = addUTCTime (fromIntegral n * 3600) t0


identityOf :: MonadFail m => Text -> m StorageIdentity
identityOf t = maybe (fail ("identity: " <> show t)) pure (mkStorageIdentity t)


disk :: MonadFail m => [StorageOperation] -> m StorageInput
disk ops = do
    i <- identityOf "volume:0f3c-55aa"
    pure (StorageInput ExternalDisk i (Set.fromList ops) [])


-- | 保存義務を評価して、削除してよい日を返す文脈。
ctx :: Bool -> StorageContext
ctx removable =
    StorageContext
        { artifactOf = \e -> if e == evidence then Just (artifact, original) else Nothing
        , mayRemoveLocation = \_ _ -> removable
        }


locationInput' :: LocationInput
locationInput' = LocationInput evidence artifact (mkId 10) (SealedLocator "sealed:aa") "山田" 1


verification
    :: Int -> VerificationKind -> VerificationResult -> Maybe ContentHash -> UTCTime -> Verification
verification n kind result observed time =
    Verification
        { verificationId = mkId n
        , verifiedLocation = mkId 20
        , verificationKind = kind
        , verifiedAt = time
        , verifiedBy = User "owner"
        , verificationMethod = "sha256"
        , expectedHash = Just original
        , observedHash = observed
        , verificationResult = result
        }


run :: StorageContext -> [StorageCommand] -> Either [StorageError] StorageState
run c = foldl' step (Right emptyStorage)
    where
        step acc command = acc >>= \s -> foldl' applyEvent s <$> decide c command s


registered :: MonadFail m => [StorageOperation] -> m [StorageCommand]
registered ops = do
    input <- disk ops
    pure [RegisterStorage (mkId 10) input, RegisterLocation (mkId 20) locationInput' t0]


currentAvailability :: StorageState -> Maybe Availability
currentAvailability s = findLocation (mkId 20) s >>= fmap observedAvailability . currentObservation


spec :: Spec
spec = do
    describe "ST1 FR-STG-001 保存先の識別情報に認証情報を含めない" $ do
        it "accepts a volume identifier and an endpoint without user information" $ do
            mkStorageIdentity "volume:0f3c-55aa" `shouldSatisfy` isJust
            mkStorageIdentity "https://s3.example.com/bucket" `shouldSatisfy` isJust
        it "rejects blank text, user information in a URL, and credential-like words" $ do
            mkStorageIdentity "  " `shouldSatisfy` isNothing
            mkStorageIdentity "https://user:pass@s3.example.com/bucket" `shouldSatisfy` isNothing
            mkStorageIdentity "smb://server/share?password=x" `shouldSatisfy` isNothing
            mkStorageIdentity "endpoint;ACCESS_KEY=abc" `shouldSatisfy` isNothing

    describe "ST6 同じ保存先を二度登録しない" $
        it "rejects a second storage with the same identity" $ do
            input <- disk [ReadObject]
            run (ctx True) [RegisterStorage (mkId 10) input, RegisterStorage (mkId 11) input]
                `shouldBe` Left [DuplicateStorageIdentity (mkId 10)]

    describe "AC-074 FR-STG-002〜003 所在の登録と状態" $ do
        it "registers several locations of one original, each starting as claimed" $ do
            commands <- registered [ReadObject, VerifyObject]
            state <-
                either (fail . show) pure $
                    run
                        (ctx True)
                        ( commands
                            <> [RegisterLocation (mkId 21) locationInput' {locationLocator = SealedLocator "sealed:bb"} t0]
                        )
            map (fmap observedAvailability . currentObservation) (findActiveLocationsOf evidence state)
                `shouldBe` [Just Claimed, Just Claimed]
        it
            "rejects the same storage and locator twice, an unknown storage, another artifact and a blank custodian"
            $ do
                commands <- registered [ReadObject]
                run (ctx True) (commands <> [RegisterLocation (mkId 21) locationInput' t0])
                    `shouldBe` Left [DuplicateLocation (mkId 20)]
                run (ctx True) [RegisterLocation (mkId 20) locationInput' t0]
                    `shouldBe` Left [StorageNotFound (mkId 10)]
                run
                    (ctx True)
                    ( commands
                        <> [ RegisterLocation
                                (mkId 21)
                                locationInput' {locationArtifact = mkId 51, locationLocator = SealedLocator "x"}
                                t0
                           ]
                    )
                    `shouldBe` Left [ArtifactMismatch evidence (mkId 51)]
                run
                    (ctx True)
                    ( commands
                        <> [ RegisterLocation
                                (mkId 21)
                                locationInput' {locationCustodian = " ", locationLocator = SealedLocator "x"}
                                t0
                           ]
                    )
                    `shouldBe` Left [BlankCustodian]
                run (ctx True) [RegisterLocation (mkId 21) locationInput' {locationEvidence = other} t0]
                    `shouldBe` Left [EvidenceNotFound other]
        it "derives verified, corrupted and missing only from verification records" $ do
            commands <- registered [ReadObject, VerifyObject]
            run (ctx True) (commands <> [RecordAvailability (mkId 20) Verified (later 1)])
                `shouldBe` Left [AvailabilityNeedsVerification Verified]
            passed <-
                either
                    (fail . show)
                    pure
                    ( run
                        (ctx True)
                        ( commands
                            <> [RecordVerification (verification 30 ContentHashVerified Passed (Just original) (later 1))]
                        )
                    )
            currentAvailability passed `shouldBe` Just Verified
            lastVerifiedAt <$> findLocation (mkId 20) passed `shouldBe` Just (Just (later 1))
            corrupted <-
                either
                    (fail . show)
                    pure
                    ( run
                        (ctx True)
                        ( commands
                            <> [ RecordVerification
                                    (verification 31 ContentHashVerified (Failed HashMismatch) (Just wrong) (later 2))
                               ]
                        )
                    )
            currentAvailability corrupted `shouldBe` Just Corrupted
        it "ST4 a later failure is not overwritten by an older success recorded afterwards" $ do
            commands <- registered [ReadObject, VerifyObject]
            state <-
                either (fail . show) pure $
                    run
                        (ctx True)
                        ( commands
                            <> [ RecordAvailability (mkId 20) Unreachable (later 5)
                               , RecordVerification (verification 30 ContentHashVerified Passed (Just original) (later 1))
                               ]
                        )
            currentAvailability state `shouldBe` Just Unreachable
            -- 過去の確認の時刻は残るが、現在の状態ではない
            lastVerifiedAt <$> findLocation (mkId 20) state `shouldBe` Just (Just (later 1))
        it "records offline and recovery with their times" $ do
            commands <- registered [ReadObject, VerifyObject]
            state <-
                either (fail . show) pure $
                    run
                        (ctx True)
                        ( commands
                            <> [RecordAvailability (mkId 20) Offline (later 1), RecordAvailability (mkId 20) Online (later 2)]
                        )
            map observedAt . locationObservations <$> findLocation (mkId 20) state
                `shouldBe` Just [later 2, later 1, t0]
            currentAvailability state `shouldBe` Just Online

    describe "ST2 FR-STG-004 対応しない操作を成功として記録しない" $ do
        it "rejects a hash verification on a storage that cannot read objects, but accepts not-performed" $ do
            commands <- registered [ListObjects]
            run
                (ctx True)
                ( commands
                    <> [RecordVerification (verification 30 ContentHashVerified Passed (Just original) (later 1))]
                )
                `shouldBe` Left [UnsupportedVerification (mkId 10) ContentHashVerified]
            run
                (ctx True)
                ( commands
                    <> [ RecordVerification (verification 30 ContentHashVerified (NotPerformed "読めない保存先") Nothing (later 1))
                       ]
                )
                `shouldSatisfy` either (const False) (const True)
        it
            "rejects a pass with different hashes, a mismatch with equal hashes, and an unexpected expected hash"
            $ do
                commands <- registered [ReadObject, VerifyObject]
                run
                    (ctx True)
                    (commands <> [RecordVerification (verification 30 ContentHashVerified Passed (Just wrong) (later 1))])
                    `shouldBe` Left [InconsistentHashResult (mkId 30)]
                run
                    (ctx True)
                    ( commands
                        <> [ RecordVerification
                                (verification 30 ContentHashVerified (Failed HashMismatch) (Just original) (later 1))
                           ]
                    )
                    `shouldBe` Left [InconsistentHashResult (mkId 30)]
                run
                    (ctx True)
                    ( commands
                        <> [ RecordVerification
                                (verification 30 ContentHashVerified Passed (Just wrong) (later 1)) {expectedHash = Just wrong}
                           ]
                    )
                    `shouldBe` Left [UnexpectedExpectedHash (mkId 30)]
        it "rejects a duplicate verification id" $ do
            commands <- registered [ReadObject, VerifyObject]
            let
                v = verification 30 ContentHashVerified Passed (Just original) (later 1)
            run (ctx True) (commands <> [RecordVerification v, RecordVerification v])
                `shouldBe` Left [DuplicateVerificationId (mkId 30)]

    describe "ST3 FR-PRS-007 保存義務が残る所在の削除を拒否する" $ do
        it "refuses to remove a location while the obligation remains, even if another copy exists" $ do
            commands <- registered [ReadObject]
            run
                (ctx False)
                ( commands
                    <> [ RegisterLocation (mkId 21) locationInput' {locationLocator = SealedLocator "x"} t0
                       , RemoveLocation (mkId 20) (reason "整理") (day 2026 7 1)
                       ]
                )
                `shouldBe` Left [ObligationActive evidence]
        it "removes it when the re-evaluation allows, keeps the record, and rejects acting on it again" $ do
            commands <- registered [ReadObject]
            state <-
                either
                    (fail . show)
                    pure
                    (run (ctx True) (commands <> [RemoveLocation (mkId 20) (reason "期限後") (day 2034 4 1)]))
            locationStatus <$> findLocation (mkId 20) state `shouldBe` Just (Removed (reason "期限後"))
            findActiveLocationsOf evidence state `shouldBe` []
            length (findLocationsOf evidence state) `shouldBe` 1
            decide (ctx True) (RecordAvailability (mkId 20) Online (later 1)) state
                `shouldBe` Left [LocationAlreadyRemoved (mkId 20)]

    describe "AC-072 FR-STG-005 保存先を変えても証憑 ID は変わらない" $
        it "keeps the evidence id when a location on another storage is added" $ do
            commands <- registered [ReadObject]
            other' <- identityOf "volume:ffff-0000"
            state <-
                either (fail . show) pure $
                    run
                        (ctx True)
                        ( commands
                            <> [ RegisterStorage (mkId 11) (StorageInput NetworkFilesystem other' Set.empty [])
                               , RegisterLocation (mkId 21) locationInput' {locationStorage = mkId 11} t0
                               ]
                        )
            map (locationEvidence . locationInput) (findLocationsOf evidence state)
                `shouldBe` [evidence, evidence]
