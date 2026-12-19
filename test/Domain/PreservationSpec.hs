{- | 法定保存（設計書 6.20, FR-PRS-001〜007, FR-ETX-001〜004, FR-RET-004〜005）。同梱の規則のデータを使う。

保存すべきこと（保存義務）・行ったこと（保存措置）・所在を分け、判断できない条件があれば適合にしないことを確かめる。
-}
module Domain.PreservationSpec (spec) where

import Data.Foldable (toList)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, nominalDay, secondsToDiffTime)
import Test.Hspec
import Test.QuickCheck (Gen, checkCoverage, choose, cover, forAll, (===))

import Data.Map.Strict qualified as Map

import Domain.Evidence (AcquisitionMethod (..))
import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Preservation
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Id (Id)
import Domain.Shared.Money (Money (..))
import Domain.Storage (Availability (..))
import Domain.Taxpayer (ConsumptionTaxStatus (..), PeriodProfile (..))
import Support.Fixtures (day, mkId, reason)
import Support.Rules
import Support.TaxpayerFixtures


evidence, regulation :: Id k
evidence = mkId 1
regulation = mkId 2


location :: Id k
location = mkId 3


-- | 電子取引の取引の日。
txDay :: Day
txDay = fromGregorian 2026 5 10


at :: Day -> UTCTime
at d = UTCTime d (secondsToDiffTime 36000)


now :: UTCTime
now = at (fromGregorian 2026 6 1)


-- | 規則の前提にすべて「はい」と答えた申告。
declaredYes :: RuleSet -> SearchArrangement -> PracticeDeclaration
declaredYes set arrangement =
    PracticeDeclaration
        arrangement
        (Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r])


verifiedAt :: UTCTime -> LocationFact
verifiedAt t = LocationFact location Verified t (Just t)


obligationInputFor :: Day -> ObligationInput
obligationInputFor base = ObligationInput OtherDocuments (Just base) (Just True) Nothing


activeObligation :: RuleSet -> PeriodProfile -> IO PreservationObligation
activeObligation set profile =
    pure $
        establishObligation
            (mkId 10)
            evidence
            (profilePeriod profile)
            (obligationInputFor txDay)
            ( calculateWith
                set
                (profileRules profile)
                (retentionInputFor profile (profileRange profile) (obligationInputFor txDay))
                Nothing
            )


tamperRecord :: TamperMeasure -> PreservationRecord
tamperRecord m =
    PreservationRecord
        (mkId 20)
        evidence
        Nothing
        (TamperPrevention m)
        now
        (declaredUser "owner")
        "受領時にタイムスタンプが付いている"
        Nothing


-- | すべての要件を満たした電子取引データの評価の入力。
compliant :: RuleSet -> PeriodProfile -> PreservationObligation -> ComplianceInput
compliant set profile obligation =
    ComplianceInput {
        ciClassification = Just ElectronicTransactionPreservation
        , ciObligations = [obligation]
        , ciRecords = [tamperRecord TimestampReceived]
        , ciTaxProfile = Just profile
        , ciDeclaration = Just (declaredYes set SalesThresholdExemption)
        , ciLocations = [verifiedAt (addUTCTime (-3600) now)]
        , ciTransactionDay = txDay
        , ciNow = now
        , ciFreshness = 30 * nominalDay
        , ciScan = Nothing
        , ciDocumentKind = Nothing
        }


resultOf :: Maybe RuleSet -> ComplianceInput -> ComplianceResult
resultOf set input = let (r, _, _) = assessCompliance set input in r


findingsOf :: Maybe RuleSet -> ComplianceInput -> [Finding]
findingsOf set input = let (_, _, fs) = assessCompliance set input in fs


prsContext :: RuleSet -> PeriodProfile -> [LocationFact] -> PreservationContext
prsContext set profile facts =
    PreservationContext {
        evidenceFacts = \e ->
            if e == evidence
                then Just (EvidenceFacts EmailAttachment txDay Nothing Nothing)
                else if e == regulation then Just (EvidenceFacts PaperOriginal txDay Nothing Nothing) else Nothing
        , profileOf = \p -> if p == profilePeriod profile then Just profile else Nothing
        , profileOn = \d -> if containsDay (profileRange profile) d then Just profile else Nothing
        , ruleSetOf = \v -> if v == ruleSetVersion set then Just set else Nothing
        , businessYearOf = Just . profileRange
        , locationFacts = \e -> if e == evidence then facts else []
        , locationOf = \l -> if l == location then Just evidence else Nothing
        }


run :: PreservationContext -> [PreservationCommand] -> Either [PreservationError] PreservationState
run ctx = foldl' step (Right emptyPreservation)
    where
        step acc c = acc >>= \s -> foldl' applyEvent s <$> decide ctx c s


-- | P-22 の入力：各要件を満たすかどうかの組。
data Gaps = Gaps {
    withRules :: Bool
    , withAnswers :: Bool
    , freshCheck :: Bool
    , withTamper :: Bool
    , withObligation :: Bool
    , knownSales :: Bool
    }
    deriving stock Show


gaps :: Gen Gaps
gaps = do
    -- 半分は欠けのない入力にする（受理側の割合を保証する）
    complete <- choose (False, True)
    if complete
        then pure (Gaps True True True True True True)
        else Gaps <$> flag <*> flag <*> flag <*> flag <*> flag <*> flag
    where
        flag = choose (False, True)


isComplete :: Gaps -> Bool
isComplete g = and [withRules g, withAnswers g, freshCheck g, withTamper g, withObligation g, knownSales g]


spec :: Spec
spec = do
    set <- runIO bundledRules
    profile <- runIO (individualProfile 2026)
    obligation <- runIO (activeObligation set profile)
    let
        ok = compliant set profile obligation

    describe "FR-PRS-005 FR-ETX-001〜004 AC-076 電子取引データの評価" $ do
        it "is compliant only when every requirement is satisfied, with the rules it used (FR-RUL-006)" $ do
            let
                (result, refs, _) = assessCompliance (Just set) ok
            base <- bundledRule "etx.preservation" 1
            limit <- bundledRule "etx.search-exemption.sales-limit" 2
            result `shouldBe` Compliant
            refs `shouldContain` [ruleRef base]
            refs `shouldContain` [ruleRef limit]
        it "needs review without an adopted rule set" $
            resultOf Nothing ok `shouldBe` NeedsReview
        it "needs review when a precondition of the rule is unanswered" $
            resultOf
                (Just set)
                ok {ciDeclaration = Just (PracticeDeclaration SalesThresholdExemption Map.empty)}
                `shouldBe` NeedsReview
        it "needs review without a declaration of the search arrangement" $
            resultOf (Just set) ok {ciDeclaration = Nothing} `shouldBe` NeedsReview
        it "does not treat a past verification as the current state (stale check needs review)" $
            resultOf (Just set) ok {ciLocations = [verifiedAt (addUTCTime (-(60 * nominalDay)) now)]}
                `shouldBe` NeedsReview
        it "needs review when the location is only claimed (never verified)" $
            resultOf (Just set) ok {ciLocations = [LocationFact location Claimed now Nothing]}
                `shouldBe` NeedsReview
        it "is non-compliant when the original is missing or corrupted, even if everything else holds" $ do
            resultOf (Just set) ok {ciLocations = [LocationFact location Missing now Nothing]}
                `shouldBe` NonCompliant
            resultOf (Just set) ok {ciLocations = [LocationFact location Corrupted now (Just now)]}
                `shouldBe` NonCompliant
        it "FR-ETX-002 does not count a hash match alone (no tamper-prevention measure)" $
            resultOf (Just set) ok {ciRecords = []} `shouldNotBe` Compliant
        it "needs review for a measure that the rule does not define" $
            resultOf (Just set) ok {ciRecords = [tamperRecord (OtherMeasure "独自の仕組み")]} `shouldBe` NeedsReview
        it "accepts the specified record system (令和 7 年度改正) as a tamper-prevention measure" $
            resultOf (Just set) ok {ciRecords = [tamperRecord SpecifiedRecordSystem]} `shouldBe` Compliant
        it "FR-ETX-004 does not grant the exemption by an export feature when its precondition is denied" $ do
            let
                denied =
                    (declaredYes set OrganizedPaperOutput) {
                        declaredAnswers =
                            Map.insert
                                (Condition "etx.download-on-request")
                                False
                                (declaredAnswers (declaredYes set OrganizedPaperOutput))
                        }
                exported =
                    PreservationRecord
                        (mkId 21)
                        evidence
                        Nothing
                        ExportedForInspection
                        now
                        (declaredUser "owner")
                        "一覧を出力"
                        Nothing
            resultOf (Just set) ok {ciDeclaration = Just denied, ciRecords = exported : ciRecords ok}
                `shouldNotBe` Compliant
        it "FR-ETX-004 is not exempt when the base-period sales exceed the limit read from the rule" $ do
            limit <- bundledRule "etx.search-exemption.sales-limit" 2
            m <- case value limit of
                Threshold m -> pure m
                other -> fail (show other)
            resultOf (Just set) ok {ciTaxProfile = Just profile {profileBaseSales = Just m}}
                `shouldBe` Compliant
            resultOf
                (Just set)
                ok {ciTaxProfile = Just profile {profileBaseSales = Just m {minor = minor m + 1}}}
                `shouldNotBe` Compliant
            resultOf (Just set) ok {ciTaxProfile = Just profile {profileBaseSales = Nothing}}
                `shouldBe` NeedsReview
        it
            "needs review on a transaction before the first day of the 50-million exemption (only the draft 10-million rule applies)"
            $ do
                limit <- bundledRule "etx.search-exemption.sales-limit" 2
                let
                    earlier = dayBefore (firstDay limit)
                findingsOf (Just set) ok {ciTransactionDay = earlier} `shouldSatisfy` any \case
                    Undetermined SearchRequirement (RuleProblem (DraftOnly _)) -> True
                    _ -> False
                resultOf (Just set) ok {ciTransactionDay = earlier} `shouldBe` NeedsReview
        it "uses a search function only when the index is built" $ do
            let
                withIndex =
                    PreservationRecord
                        (mkId 22)
                        evidence
                        Nothing
                        SearchIndexBuilt
                        now
                        (declaredUser "owner")
                        "索引を作成"
                        Nothing
                searching = Just (declaredYes set SearchFunction)
            resultOf (Just set) ok {ciDeclaration = searching} `shouldNotBe` Compliant
            resultOf (Just set) ok {ciDeclaration = searching, ciRecords = withIndex : ciRecords ok}
                `shouldBe` Compliant
        it "under the grace measure, does not require a tamper-prevention measure" $
            resultOf (Just set) ok {ciDeclaration = Just (declaredYes set GraceMeasure), ciRecords = []}
                `shouldBe` Compliant
        it "is not applicable to a non-statutory reference and needs review for an unclassified one" $ do
            resultOf (Just set) ok {ciClassification = Just NonStatutoryReference} `shouldBe` NotApplicable
            resultOf (Just set) ok {ciClassification = Nothing} `shouldBe` NeedsReview
            resultOf (Just set) ok {ciClassification = Just PendingClassification} `shouldBe` NeedsReview
        it "needs review for scanner preservation without scan facts (FR-SCN-001)" $
            resultOf (Just set) ok {ciClassification = Just ScannerPreservation} `shouldBe` NeedsReview
        it "is not compliant without an obligation" $
            resultOf (Just set) ok {ciObligations = []} `shouldNotBe` Compliant

    describe "P-22 FR-PRS-005 AC-081 規則の欠落・前提の欠落・未確認の所在があれば Compliant にならない" $
        it "is compliant exactly when nothing is missing" $
            checkCoverage $
                forAll gaps \g ->
                    let
                        input =
                            ok {
                                ciDeclaration =
                                    Just
                                        ( if withAnswers g
                                            then declaredYes set SalesThresholdExemption
                                            else PracticeDeclaration SalesThresholdExemption Map.empty
                                        )
                                , ciLocations = [if freshCheck g then verifiedAt now else LocationFact location Claimed now Nothing]
                                , ciRecords = [tamperRecord TimestampReceived | withTamper g]
                                , ciObligations = [obligation | withObligation g]
                                , ciTaxProfile = Just (if knownSales g then profile else profile {profileBaseSales = Nothing})
                                }
                        result = resultOf (if withRules g then Just set else Nothing) input
                    in
                        cover 30 (isComplete g) "complete"
                            $ cover 30 (not (isComplete g)) "with a gap"
                            $ (result == Compliant) === isComplete g

    describe "FR-PRS-001〜004 分類・保存義務・保存措置（decide）" $ do
        let
            ctx = prsContext set profile [verifiedAt now]
        it "classifies by the acquisition route and keeps the user's later classification as history" $ do
            state <-
                either
                    (fail . show)
                    pure
                    ( run
                        ctx
                        [ ClassifyEvidence evidence Nothing
                        , ClassifyEvidence evidence (Just (ScannerPreservation, reason "紙で受領"))
                        ]
                    )
            map classifiedProfile (classificationHistory evidence state)
                `shouldBe` [ScannerPreservation, ElectronicTransactionPreservation]
        it "rejects an unchanged classification, a pending one by the user, and an unknown evidence" $ do
            run ctx [ClassifyEvidence evidence Nothing, ClassifyEvidence evidence Nothing]
                `shouldBe` Left [ClassificationUnchanged evidence]
            run ctx [ClassifyEvidence evidence (Just (PendingClassification, reason "未定"))]
                `shouldBe` Left [UserClassificationPending]
            run ctx [ClassifyEvidence (mkId 99) Nothing] `shouldBe` Left [EvidenceNotFound (mkId 99)]
        it "establishes an obligation with the retention computed from the taxable period's profile" $ do
            state <-
                either
                    (fail . show)
                    pure
                    (run ctx [EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)])
            case findObligationsOf evidence state of
                [o] -> retentionGaps (recordedResult (latestRetention o)) `shouldBe` []
                other -> expectationFailure (show other)
        it "rejects an obligation for a non-statutory reference, an unknown period and a duplicate id" $ do
            other <- periodId "TP1999"
            run
                ctx
                [ ClassifyEvidence evidence (Just (NonStatutoryReference, reason "参考"))
                , EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)
                ]
                `shouldBe` Left [NotStatutory evidence]
            run ctx [EstablishObligation (mkId 10) evidence other (obligationInputFor txDay)]
                `shouldBe` Left [TaxPeriodNotFound other]
            run
                ctx
                [ EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)
                , EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)
                ]
                `shouldBe` Left [DuplicateObligationId (mkId 10)]
        it "FR-RET-005 recalculates as a new record and keeps the earlier one" $ do
            let
                establish = [EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)]
                exempt = prsContext set profile {profileConsumptionTax = ExemptBusiness} [verifiedAt now]
            run ctx (establish <> [RecalculateRetention (mkId 10) (reason "再計算")])
                `shouldBe` Left [RetentionUnchanged (mkId 10)]
            state <- either (fail . show) pure (run ctx establish)
            recalculated <-
                either
                    (fail . show)
                    pure
                    (foldl' applyEvent state <$> decide exempt (RecalculateRetention (mkId 10) (reason "免税事業者に訂正")) state)
            o <- maybe (fail "obligation") pure (findObligation (mkId 10) recalculated)
            map (length . retentionComponents . recordedResult) (toList (obligationRetention o))
                `shouldBe` [1, 2]
            fmap recordedReason (toList (obligationRetention o)) `shouldBe` [Just (reason "免税事業者に訂正"), Nothing]
        it "E-PRS-002 refuses to release an obligation before its retention ends and releases it after" $ do
            state <-
                either
                    (fail . show)
                    pure
                    (run ctx [EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)])
            o <- maybe (fail "obligation") pure (findObligation (mkId 10) state)
            until' <-
                maybe
                    (fail "no retention")
                    (pure . componentUntil)
                    (longestRetention (recordedResult (latestRetention o)))
            decide ctx (ReleaseObligation (mkId 10) (reason "期限前") until') state `shouldSatisfy` \case
                Left [ObligationActive _ (Retaining _)] -> True
                _ -> False
            released <-
                either
                    (fail . show)
                    pure
                    ( foldl' applyEvent state
                        <$> decide ctx (ReleaseObligation (mkId 10) (reason "期限後") (dayAfter until')) state
                    )
            obligationStatus <$> findObligation (mkId 10) released `shouldSatisfy` \case
                Just (Released _ refs) -> not (null refs)
                _ -> False
            decide ctx (ReleaseObligation (mkId 10) (reason "二度目") (dayAfter until')) released
                `shouldBe` Left [ObligationAlreadyReleased (mkId 10)]
        it
            "FR-RET-004 AC-077 keeps blocking deletion until the obligation is released, even after the deadline"
            $ do
                state <-
                    either
                        (fail . show)
                        pure
                        ( run
                            ctx
                            [ ClassifyEvidence evidence Nothing
                            , EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)
                            ]
                        )
                releaseBlockers ctx (day 2026 6 1) evidence state `shouldSatisfy` \case
                    [ObligationStillActive _ (Retaining _)] -> True
                    _ -> False
                releaseBlockers ctx (day 2026 6 1) evidence emptyPreservation `shouldBe` [NotClassified]
                unobliged <- either (fail . show) pure (run ctx [ClassifyEvidence evidence Nothing])
                releaseBlockers ctx (day 2026 6 1) evidence unobliged `shouldBe` [NoObligationEstablished]
        it
            "rejects a blank record, a record for another evidence's obligation or location, and an unknown regulation"
            $ do
                let
                    record = (tamperRecord TimestampApplied) {recordDetail = " "}
                run ctx [RecordPreservation record] `shouldBe` Left [BlankDetail]
                run ctx [RecordPreservation (tamperRecord TimestampApplied) {recordLocation = Just (mkId 98)}]
                    `shouldBe` Left [LocationOfOtherEvidence (mkId 98)]
                run ctx [RecordPreservation (tamperRecord TimestampApplied) {recordObligation = Just (mkId 97)}]
                    `shouldBe` Left [ObligationOfOtherEvidence (mkId 97)]
                run ctx [RecordPreservation (tamperRecord (ProcessingRegulation (mkId 96)))]
                    `shouldBe` Left [RegulationEvidenceNotFound (mkId 96)]
                run ctx [RecordPreservation (tamperRecord (ProcessingRegulation regulation))]
                    `shouldSatisfy` either (const False) (const True)
        it "records an assessment with its basis and supersedes only the latest one (FR-PRS-005, P-23)" $ do
            let
                setup =
                    [ ClassifyEvidence evidence Nothing
                    , EstablishObligation (mkId 10) evidence (profilePeriod profile) (obligationInputFor txDay)
                    , RecordPreservation (tamperRecord TimestampReceived)
                    , DeclarePractice (profilePeriod profile) (declaredYes set SalesThresholdExemption)
                    , AssessCompliance (mkId 30) evidence now (30 * nominalDay) Nothing
                    ]
            state <- either (fail . show) pure (run ctx setup)
            case findAssessmentsOf evidence state of
                [a] -> do
                    complianceResult a `shouldBe` Compliant
                    complianceRuleSet a `shouldBe` Just (profileRules profile)
                    complianceRules a `shouldSatisfy` (not . null)
                other -> expectationFailure (show other)
            next <-
                either
                    (fail . show)
                    pure
                    ( foldl' applyEvent state
                        <$> decide ctx (AssessCompliance (mkId 31) evidence now (30 * nominalDay) (Just (mkId 30))) state
                    )
            decide ctx (AssessCompliance (mkId 32) evidence now (30 * nominalDay) (Just (mkId 30))) next
                `shouldBe` Left [SupersededNotLatest (mkId 30)]
            -- 前の評価は残る
            complianceResult <$> findAssessment (mkId 30) next `shouldBe` Just Compliant
