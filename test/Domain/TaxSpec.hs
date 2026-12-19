-- | 税務の P0 部分（設計書 6.16.1・6.16.4, FR-TAX-001〜004, 008, 014）。同梱の規則のデータを使う。
module Domain.TaxSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Shared.Money (Currency (..), Money (..), RoundingMethod (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax
import Domain.Taxpayer (PeriodProfile (..))
import Support.Fixtures (mkId, reason)
import Support.Rules
import Support.TaxpayerFixtures


subject :: EntityRef
subject = RefFact (mkId 1)


at :: UTCTime
at = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 0)


taxContext :: RuleSet -> PeriodProfile -> TaxContext
taxContext set profile =
    TaxContext {
        subjectExists = (== subject)
        , evidenceExists = (== mkId 2)
        , profileOf = \p -> if p == profilePeriod profile then Just profile else Nothing
        , ruleSetOf = \v -> if v == ruleSetVersion set then Just set else Nothing
        , counterpartyExists = const False
        , methodOf = const Nothing
        , roundingFor = const Down
        }


inputFor :: PeriodProfile -> RuleId -> TaxAssessmentInput
inputFor profile rule =
    TaxAssessmentInput {
        taxSubject = subject
        , taxPeriod = profilePeriod profile
        , taxEvidence = [mkId 2]
        , taxCategory = Taxable
        , taxRate = Just (1 / 10)
        , taxableAmount = Just (Money JPY 100000)
        , taxAmount = Just (Money JPY 10000)
        , taxRule = rule
        , taxCounterparty = Nothing
        , taxTransactionDay = Nothing
        , taxSupplierTotal = Nothing
        , taxAmountIncludedTotal = Nothing
        , taxAnswers = Nothing
        }


spec :: Spec
spec = do
    set <- runIO bundledRules
    profile <- runIO (individualProfile 2026)
    two <- runIO (bundledRule "consumption-tax.special-two-tenths" 1)
    let
        ctx = taxContext set profile
        assessed i input =
            either
                (const emptyTaxState)
                (foldl' applyEvent emptyTaxState)
                (decide ctx (AssessTax i input at) emptyTaxState)

    describe "FR-TAX-003 FR-RUL-006 判定は当時の課税期間の属性と規則の版で行い、規則を記録する" $ do
        let
            rid = ruleId two
        it "records the rule it used and the rule set version" $ do
            let
                state = assessed (mkId 10) (inputFor profile rid)
            case findTaxAssessmentsOf subject state of
                [a] -> do
                    taxAssessmentBasis a `shouldBe` RuleBasis (ruleRef two)
                    taxAssessmentRules a `shouldBe` profileRules profile
                    needsReview a `shouldBe` False
                other -> expectationFailure (show other)
        it "needs review when the period is outside the rule (RuleGap), without rejecting the record" $ do
            later <- individualProfile 2028
            let
                state =
                    either (const emptyTaxState) (foldl' applyEvent emptyTaxState) $
                        decide (taxContext set later) (AssessTax (mkId 10) (inputFor later rid) at) emptyTaxState
            map needsReview (findTaxAssessmentsOf subject state) `shouldBe` [True]
        it "needs review when only a draft rule applies" $ do
            draft <- bundledRule "etx.search-exemption.sales-limit" 1
            draftYear <- individualProfile 2022
            let
                state =
                    either (const emptyTaxState) (foldl' applyEvent emptyTaxState) $
                        decide
                            (taxContext set draftYear)
                            (AssessTax (mkId 10) (inputFor draftYear (ruleId draft)) at)
                            emptyTaxState
            map taxAssessmentBasis (findTaxAssessmentsOf subject state) `shouldSatisfy` \case
                [NoRuleBasis (DraftOnly _)] -> True
                _ -> False

    describe "FR-TAX-014 再評価は新しい判定で、元の判定を残す" $ do
        let
            rid = ruleId two
        it "supersedes the earlier assessment with a reason and keeps both" $ do
            let
                first = assessed (mkId 10) (inputFor profile rid)
            next <-
                either
                    (fail . show)
                    pure
                    ( foldl' applyEvent first
                        <$> decide
                            ctx
                            ( ReassessTax
                                (mkId 11)
                                (mkId 10)
                                (inputFor profile rid) {taxCategory = NonTaxable}
                                at
                                (reason "非課税に訂正")
                            )
                            first
                    )
            map taxAssessmentId (findTaxAssessmentsOf subject next) `shouldBe` [mkId 11, mkId 10]
            taxAssessmentStatus <$> findTaxAssessment (mkId 10) next
                `shouldBe` Just (Superseded (mkId 11) (reason "非課税に訂正"))
            taxCategory . taxAssessmentInput <$> findTaxAssessment (mkId 10) next `shouldBe` Just Taxable
            decide ctx (ReassessTax (mkId 12) (mkId 10) (inputFor profile rid) at (reason "二度目")) next
                `shouldBe` Left [AlreadySuperseded (mkId 10)]
        it "rejects a reassessment of another subject or of an unknown assessment" $ do
            let
                first = assessed (mkId 10) (inputFor profile rid)
            decide
                ctx
                ( ReassessTax
                    (mkId 11)
                    (mkId 10)
                    (inputFor profile rid) {taxSubject = RefFact (mkId 9)}
                    at
                    (reason "x")
                )
                first
                `shouldSatisfy` \case
                    Left es -> DifferentSubject (mkId 10) `elem` es
                    Right _ -> False
            decide ctx (ReassessTax (mkId 11) (mkId 99) (inputFor profile rid) at (reason "x")) first
                `shouldBe` Left [TaxAssessmentNotFound (mkId 99)]

    describe "FR-TAX-001 入力の検査" $ do
        let
            rid = ruleId two
        it "collects every violation" $
            decide
                ctx
                ( AssessTax
                    (mkId 10)
                    (inputFor profile rid) {taxSubject = RefFact (mkId 9), taxEvidence = [mkId 8], taxRate = Just 2}
                    at
                )
                emptyTaxState
                `shouldBe` Left [SubjectNotFound (RefFact (mkId 9)), EvidenceNotFound (mkId 8), InvalidTaxRate]
        it "rejects an unknown period and a duplicate id" $ do
            unknown <- periodId "TP1999"
            decide ctx (AssessTax (mkId 10) (inputFor profile rid) {taxPeriod = unknown} at) emptyTaxState
                `shouldBe` Left [TaxPeriodNotFound unknown]
            decide
                ctx
                (AssessTax (mkId 10) (inputFor profile rid) at)
                (assessed (mkId 10) (inputFor profile rid))
                `shouldBe` Left [DuplicateTaxAssessmentId (mkId 10)]
        it "FR-TAX-001 produces tax events only (it never generates journals)" $
            decide ctx (AssessTax (mkId 10) (inputFor profile rid) at) emptyTaxState `shouldSatisfy` \case
                Right [TaxAssessed _] -> True
                _ -> False
