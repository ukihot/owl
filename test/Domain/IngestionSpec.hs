module Domain.IngestionSpec (spec) where

import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Data.Text qualified as T

import Domain.Ingestion
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (parseSha256)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures

import Domain.Evidence qualified as E
import Domain.Fact qualified as F


profile :: ProfileInput
profile =
    ProfileInput
        Utf8
        ','
        1
        (Named "日付", YmdSlash)
        (Signed (Named "金額"))
        (AmountFormat True Minus)
        [Named "摘要"]
        Nothing
        Nothing
        (Just (Named "残高"))


header :: [Text]
header = ["摘要", "日付", "残高", "金額"]


cells :: [Text]
cells = ["  機材の代金 ", "2027/02/10", "1,000", "-2,000"]


batchId :: Int -> Id 'KImport
batchId = mkId . (+ 700)


obs :: Int -> Id 'KObservation
obs = mkId . (+ 720)


recordedFact :: Id 'KFact
recordedFact = mkId 740


file :: Char -> E.ContentHash -> E.EvidenceInput
file name hash =
    E.EvidenceInput {
        E.eiArtifact = mkId (750 + fromEnum name)
        , E.eiHash = hash
        , E.eiSize = 30
        , E.eiMediaType = "text/csv"
        , E.eiOriginalName = T.singleton name <> ".csv"
        , E.eiAcquisition =
            E.Acquisition E.WebDownload (UTCTime (day 2027 2 1) 0) (declaredUser "owner") Nothing Nothing
        , E.eiKind = E.BankStatement
        , E.eiNote = Nothing
        }


withImport
    :: ProfileInput
    -> (IngestionContext -> IngestionState -> E.ContentHash -> E.ContentHash -> Expectation)
    -> Expectation
withImport contents verify =
    case ( decide context (DefineImportProfile "bank" contents) emptyIngestion
         , E.mkContentHash (T.replicate 64 "a")
         , E.mkContentHash (T.replicate 64 "b")
         ) of
        (Right effects, Right a, Right b) -> verify context (ingestionState emptyIngestion effects) a b
        result -> expectationFailure ("fixture rejected: " <> show result)
    where
        context = IngestionContext E.emptyEvidenceState (== bank) (== recordedFact)


ingestionState :: IngestionState -> [IngestionEffect] -> IngestionState
ingestionState =
    foldl'
        ( \state effect -> case effect of IngestionChanged event -> applyEvent state event; IngestionEvidence _ -> state
        )


importFile :: Int -> E.ContentHash -> [(Id 'KObservation, RawRow)] -> IngestionCommand
importFile n hash rows =
    ImportStatement
        (batchId n)
        (mkId (750 + n))
        (file (if n == 1 then 'a' else 'b') hash)
        (ProfileRef "bank" 1)
        bank
        Nothing
        header
        rows


withEvents
    :: Either [IngestionError] [IngestionEffect] -> ([IngestionEffect] -> Expectation) -> Expectation
withEvents result verify = either (expectationFailure . ("command rejected: " <>) . show) verify result


spec :: Spec
spec = do
    describe "FR-IMP-002 FR-IMP-003 FR-IMP-004 FR-IMP-007 行と取込プロファイル" $ do
        it "normalizes reordered named columns, signed amounts and whitespace" $
            normalizeRow profile header 2 cells
                `shouldBe` Right (NormalizedRow (day 2027 2 10) (yen (-2000)) "機材の代金" Nothing Nothing (Just (yen 1000)))
        it "reports invalid amount and invalid calendar dates with original cells and row number" $ do
            let
                invalid = ["", "2027/02/29", "", "1,00"]
            normalizeRow profile header 8 invalid
                `shouldBe` Left (RowError 8 invalid [InvalidDate "2027/02/29", InvalidAmount "1,00"])
        it "counts failed rows and retains read cells and profile version in one import event" $
            withImport profile $ \context state hash _ ->
                withEvents
                    (decide context (importFile 1 hash [(obs 1, RawRow cells), (obs 2, RawRow ["bad"])]) state)
                    $ \effects -> do
                        let
                            imported = ingestionState state effects
                        fmap batchResult (findImport (batchId 1) imported)
                            `shouldSatisfy` (\case Just (ImportResult 2 1 0 0 1 [RowError 3 ["bad"] _]) -> True; _ -> False)
                        observationRaw <$> findObservation (obs 1) imported `shouldBe` Just cells
                        batchProfile <$> findImport (batchId 1) imported `shouldBe` Just (ProfileRef "bank" 1)
                        effects
                            `shouldSatisfy` ( \case
                                                [IngestionEvidence (E.EvidenceAcquired _), IngestionChanged (StatementImported _ _)] -> True
                                                _ -> False
                                            )
        it "rejects or accepts amount cells in both generated classes" $
            checkCoverage $
                forAll (elements [(True, "5,300"), (True, "-2"), (False, "2,30"), (False, "1e5")]) $ \(valid, raw) ->
                    cover 40 valid "valid amount" $
                        cover 40 (not valid) "invalid amount" $
                            case normalizeRow profile header 2 ["x", "2027/02/10", "", raw] of
                                Right _ -> valid
                                Left _ -> not valid
    describe "I1 I2 I3 I4 FR-IMP-005 FR-IMP-006 FR-IMP-008 FR-MAT-003 FR-MAT-005" $ do
        it "does not duplicate a previous import of the same source and profile" $
            withImport profile $ \context state hash _ ->
                withEvents (decide context (importFile 1 hash [(obs 1, RawRow cells)]) state) $ \effects ->
                    decide context (importFile 2 hash [(obs 3, RawRow cells)]) (ingestionState state effects)
                        `shouldRejectWith` AlreadyImported (batchId 1)
        it
            "preserves identical rows within one file and recognizes matching positions across files with balances"
            $ withImport profile
            $ \context state a b ->
                withEvents (decide context (importFile 1 a [(obs 1, RawRow cells), (obs 2, RawRow cells)]) state) $ \effects -> do
                    let
                        first = ingestionState state effects
                    observationResolution <$> findObservation (obs 2) first `shouldBe` Just Unresolved
                    withEvents (decide context (importFile 2 b [(obs 3, RawRow cells), (obs 4, RawRow cells)]) first) $ \more -> do
                        let
                            second = ingestionState first more
                        observationResolution <$> findObservation (obs 3) second
                            `shouldBe` Just (Duplicate (obs 1) FingerprintMatch)
                        observationResolution <$> findObservation (obs 4) second
                            `shouldBe` Just (Duplicate (obs 2) FingerprintMatch)
        it "keeps uncertain duplicates unresolved and requires an explicit identity decision" $
            withImport profile {profileBalance = Nothing} $ \context state a b ->
                withEvents (decide context (importFile 1 a [(obs 1, RawRow cells)]) state) $ \effects -> do
                    let
                        first = ingestionState state effects
                    withEvents (decide context (importFile 2 b [(obs 2, RawRow cells)]) first) $ \more -> do
                        let
                            second = ingestionState first more
                        fmap observationResolution (findObservation (obs 2) second) `shouldBe` Just Unresolved
                        fmap observationDuplicateCandidate (findObservation (obs 2) second) `shouldBe` Just (Just (obs 1))
                        decide context (IdentifyObservation (obs 2) (mkId 999) (declaredUser "owner") why) second
                            `shouldRejectWith` ImportFactUnavailable (mkId 999)
                        withEvents
                            (decide context (IdentifyObservation (obs 2) recordedFact (declaredUser "owner") why) second)
                            $ \identified -> do
                                let
                                    third = ingestionState second identified
                                fmap observationResolution (findObservation (obs 2) third)
                                    `shouldBe` Just (Identified recordedFact (declaredUser "owner") why)
                                decide context (IgnoreObservation (obs 2) why) third
                                    `shouldRejectWith` ObservationAlreadyResolved (obs 2)
                                withEvents (decide context (UnresolveObservation (obs 2) why) third) $ \unresolved -> do
                                    let
                                        fourth = ingestionState third unresolved
                                    fmap observationResolution (findObservation (obs 2) fourth) `shouldBe` Just Unresolved
                                    fmap observationRaw (findObservation (obs 2) fourth) `shouldBe` Just cells
        it "rejects reusing an observation ID twice in the same batch" $
            withImport profile $ \context state hash _ ->
                decide context (importFile 1 hash [(obs 1, RawRow cells), (obs 1, RawRow cells)]) state
                    `shouldRejectWith` DuplicateObservationId (obs 1)
        it "FR-MAT-002 never re-suggests a rejected candidate and gives reasons for the remaining candidate" $
            withImport profile $ \context state hash _ ->
                withEvents (decide context (importFile 1 hash [(obs 1, RawRow cells)]) state) $ \effects ->
                    let
                        imported = ingestionState state effects
                        alternative = mkId 741
                        content =
                            F.FactContent
                                F.Payment
                                (F.FactDates (day 2027 2 11) Nothing Nothing Nothing Nothing)
                                "機材の代金"
                                Nothing
                                (yen 2000)
                                []
                                Nothing
                        facts = [(recordedFact, content), (alternative, content)]
                    in
                        withEvents (decide context (RejectCandidate (obs 1) recordedFact why) imported) $ \rejected -> do
                            let
                                candidates = matchCandidates (const Nothing) (obs 1) facts (ingestionState imported rejected)
                            candidates
                                `shouldBe` [MatchCandidate (RefFact alternative) [AmountEqual, DateWithin 1, DescriptionSimilar ["機材の代金"]]]
        it
            "FR-MAT-002 FR-MST-004 compares the row's counterparty with the current name of the fact's counterparty"
            $ withImport profile {profileCounterparty = Just (Named "摘要")}
            $ \context state hash _ ->
                withEvents (decide context (importFile 1 hash [(obs 1, RawRow cells)]) state) $ \effects -> do
                    let
                        imported = ingestionState state effects
                        party = mkId 750
                        content =
                            F.FactContent
                                F.Payment
                                (F.FactDates (day 2027 2 11) Nothing Nothing Nothing Nothing)
                                "代金"
                                (Just party)
                                (yen 2000)
                                []
                                Nothing
                        reasonsWith name =
                            concat
                                [ rs
                                | MatchCandidate _ rs <-
                                    matchCandidates
                                        (\i -> if i == party then Just name else Nothing)
                                        (obs 1)
                                        [(recordedFact, content)]
                                        imported
                                ]
                    reasonsWith "機材の代金" `shouldContain` [CounterpartySimilar ["機材の代金"]]
                    filter isCounterparty (reasonsWith "別の取引先") `shouldBe` []
        it "FR-IMP-005 records the stable SHA-256 of the normalized fingerprint input" $ do
            E.mkContentHash "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                `shouldBe` Right (E.hashContent "abc")
            withImport profile $ \context state hash _ ->
                withEvents (decide context (importFile 1 hash [(obs 1, RawRow cells), (obs 2, RawRow cells)]) state) $ \effects -> do
                    let
                        imported = ingestionState state effects
                    let
                        fingerprints = map (\i -> observationFingerprint <$> findObservation i imported) [obs 1, obs 2]
                    fingerprints `shouldSatisfy` (\case [Just first, Just second] -> first /= second; _ -> False)
                    fingerprints
                        `shouldBe` map
                            parseSha256
                            [ "363849756a97b7cfe8857e2dbaa388464c63e8b461635367b32f50bf531bdec7"
                            , "bbced4742e633e2349eb287f6afe09926d6c9aad8ae25ccb3f72ba6a0fec5f01"
                            ]


isCounterparty :: MatchReason -> Bool
isCounterparty = \case
    CounterpartySimilar _ -> True
    _ -> False
