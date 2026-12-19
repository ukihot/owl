{- | 適格請求書発行事業者の登録状況と仕入税額控除・経過措置
（設計書 6.16.2・6.16.3, FR-TAX-010〜013）。同梱の規則のデータを使う。

経過措置の割合・期間・上限は規則のデータから読み、境界日（切替日の前日・当日）で確かめる。
登録状況は取引時点のものを用い、確認できない場合は要確認にする。
-}
module Domain.Tax.InputCreditSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Evidence (DocumentFields (..), TaxRateAmount (..), noDocumentFields)
import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (Currency (..), Money (..), RoundingMethod (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax
import Domain.Tax.Registration
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , ConsumptionTaxStatus (..)
    , PeriodProfile (..)
    , profileConsumptionTax
    )
import Support.Fixtures (mkId, reason)
import Support.Rules
import Support.TaxpayerFixtures


subject :: EntityRef
subject = RefFact (mkId 1)


supplier :: CounterpartyId
supplier = mkId 5


at :: UTCTime
at = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 0)


taxContext :: RuleSet -> PeriodProfile -> TaxContext
taxContext set profile =
    TaxContext {
        subjectExists = (== subject)
        , evidenceExists = (== mkId 2)
        , profileOf = \p -> if p == profilePeriod profile then Just profile else Nothing
        , ruleSetOf = \v -> if v == ruleSetVersion set then Just set else Nothing
        , counterpartyExists = (== supplier)
        , methodOf = const (Just GeneralTaxation)
        , roundingFor = const Down
        }


yesAnswers :: RuleSet -> Map.Map Condition Bool
yesAnswers set = Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r]


inputFor :: RuleSet -> PeriodProfile -> Day -> TaxAssessmentInput
inputFor set profile day =
    TaxAssessmentInput {
        taxSubject = subject
        , taxPeriod = profilePeriod profile
        , taxEvidence = [mkId 2]
        , taxCategory = Taxable
        , taxRate = Just (1 / 10)
        , taxableAmount = Just (Money JPY 100000)
        , taxAmount = Just (Money JPY 10000)
        , taxRule = transitionalRule
        , taxCounterparty = Just supplier
        , taxTransactionDay = Just day
        , taxSupplierTotal = Just (Money JPY 110000)
        , taxAmountIncludedTotal = Just (Money JPY 110000)
        , taxAnswers = Just (yesAnswers set)
        }


checkFor :: RegistrationStatus -> RegistrationCheck
checkFor status =
    RegistrationCheck {
        checkId = mkId 50
        , checkCounterparty = supplier
        , checkNumber = "T1234567890123"
        , checkFormatValid = True
        , checkStatus = status
        , checkCheckedAt = at
        , checkSource = "適格請求書発行事業者公表サイト"
        }


runCommands :: TaxContext -> [TaxCommand] -> Either [TaxError] TaxState
runCommands ctx = foldl' step (Right emptyTaxState)
    where
        step acc c = acc >>= \s -> foldl' applyEvent s <$> decide ctx c s


assessed :: TaxContext -> [TaxCommand] -> IO TaxAssessment
assessed ctx commands = do
    state <- either (fail . show) pure (runCommands ctx commands)
    case findTaxAssessmentsOf subject state of
        a : _ -> pure a
        [] -> fail "no assessment"


spec :: Spec
spec = do
    set <- runIO bundledRules
    profile2026 <- runIO (individualProfile 2026)
    profile2027 <- runIO (individualProfile 2027)
    profile2030 <- runIO (individualProfile 2030)
    let
        ctx2026 = taxContext set profile2026
        ctx2027 = taxContext set profile2027
        ctx2030 = taxContext set profile2030

    describe "FR-TAX-010 登録状況の記録と取引時点の判定" $ do
        it "distinguishes format validity from confirmed registration" $ do
            state <-
                either
                    (fail . show)
                    pure
                    ( runCommands
                        ctx2026
                        [CheckRegistration (checkFor RegistrationUnknown) {checkNumber = "123", checkFormatValid = True}]
                    )
            case findRegistrationChecksOf supplier state of
                [c] -> checkFormatValid c `shouldBe` False
                other -> expectationFailure (show other)
            registrationStandingOn (fromGregorian 2026 5 1) supplier state `shouldBe` StandingUnknown
        it "uses the registration period at the transaction day, not the current status" $ do
            state <-
                either
                    (fail . show)
                    pure
                    ( runCommands
                        ctx2026
                        [ CheckRegistration
                            (checkFor (RegistrationActive (fromGregorian 2026 4 1) (Just (fromGregorian 2026 9 30))))
                        ]
                    )
            registrationStandingOn (fromGregorian 2026 3 31) supplier state
                `shouldBe` StandingNotRegistered
            registrationStandingOn (fromGregorian 2026 4 1) supplier state `shouldBe` StandingRegistered
            registrationStandingOn (fromGregorian 2026 9 30) supplier state `shouldBe` StandingRegistered
            registrationStandingOn (fromGregorian 2026 10 1) supplier state
                `shouldBe` StandingNotRegistered
        it "lets the latest check win and keeps the history" $ do
            state <-
                either
                    (fail . show)
                    pure
                    ( runCommands
                        ctx2026
                        [ CheckRegistration (checkFor (RegistrationActive (fromGregorian 2023 10 1) Nothing))
                        , CheckRegistration (checkFor RegistrationInactive) {checkId = mkId 51}
                        ]
                    )
            length (findRegistrationChecksOf supplier state) `shouldBe` 2
            registrationStandingOn (fromGregorian 2026 5 1) supplier state
                `shouldBe` StandingNotRegistered
        it "rejects a blank source, an inverted period, an unknown counterparty and a duplicate id" $ do
            decide ctx2026 (CheckRegistration (checkFor RegistrationUnknown) {checkSource = " "}) emptyTaxState
                `shouldBe` Left [BlankRegistrationSource]
            decide
                ctx2026
                ( CheckRegistration
                    (checkFor (RegistrationActive (fromGregorian 2026 10 1) (Just (fromGregorian 2026 9 30))))
                )
                emptyTaxState
                `shouldBe` Left [InvalidRegistrationPeriod]
            decide
                ctx2026
                (CheckRegistration (checkFor RegistrationUnknown) {checkCounterparty = mkId 99})
                emptyTaxState
                `shouldBe` Left [CounterpartyNotFound (mkId 99)]
            state <-
                either (fail . show) pure (runCommands ctx2026 [CheckRegistration (checkFor RegistrationUnknown)])
            decide ctx2026 (CheckRegistration (checkFor RegistrationUnknown)) state
                `shouldBe` Left [DuplicateRegistrationCheckId (mkId 50)]

    describe "FR-TAX-011 適格請求書の記載事項" $ do
        let
            complete =
                noDocumentFields {
                    dfTransactionDate = Just (fromGregorian 2026 5 1)
                    , dfAmount = Just (Money JPY 110000)
                    , dfIssuer = Just "仕入先"
                    , dfRecipient = Just "自社"
                    , dfRegistrationNumber = Just "T1234567890123"
                    , dfContent = Just "部品"
                    , dfTaxBreakdown = Just [TaxRateAmount (1 / 10) (Money JPY 100000) (Money JPY 10000)]
                    }
        it "accepts a complete confirmed invoice" $
            assessQualifiedInvoiceFields True complete
                `shouldBe` QualifiedInvoiceAssessment QualifiedInvoiceComplete [] []
        it "lists the missing items of a confirmed invoice" $ do
            let
                result = assessQualifiedInvoiceFields True noDocumentFields
            qiaResult result `shouldBe` QualifiedInvoiceIncomplete
            qiaMissing result
                `shouldContain` [IssuerItem, RegistrationNumberItem, TransactionDateItem, ContentItem, TaxBreakdownItem]
        it "needs review for unconfirmed extraction and for a breakdown that does not add up" $ do
            qiaResult (assessQualifiedInvoiceFields False complete) `shouldBe` QualifiedInvoiceNeedsReview
            qiaResult
                ( assessQualifiedInvoiceFields
                    True
                    complete {dfTaxBreakdown = Just [TaxRateAmount (1 / 10) (Money JPY 90000) (Money JPY 9000)]}
                )
                `shouldBe` QualifiedInvoiceNeedsReview
            qiaResult
                (assessQualifiedInvoiceFields True complete {dfRegistrationNumber = Just "T123"})
                `shouldBe` QualifiedInvoiceIncomplete

    describe "FR-TAX-012・013 仕入税額控除と経過措置" $ do
        it "credits the full tax amount for a registered supplier, recording the rule and calculation" $ do
            a <-
                assessed
                    ctx2026
                    [ CheckRegistration (checkFor (RegistrationActive (fromGregorian 2023 10 1) Nothing))
                    , AssessInputCredit (mkId 10) (inputFor set profile2026 (fromGregorian 2026 5 1)) at
                    ]
            taxAssessmentDeduction a `shouldBe` DeductionEligible (Money JPY 10000)
            qualified <- bundledRule "consumption-tax.input-credit.qualified" 1
            taxAssessmentDeductionRules a `shouldContain` [ruleRef qualified]
            taxAssessmentRegistration a `shouldBe` Just StandingRegistered
            needsReview a `shouldBe` False
        it "applies the transitional percentage of the transaction day at each boundary" $ do
            first <- bundledRule "consumption-tax.input-credit.transitional" 1
            second <- bundledRule "consumption-tax.input-credit.transitional" 2
            third <- bundledRule "consumption-tax.input-credit.transitional" 3
            fourth <- bundledRule "consumption-tax.input-credit.transitional" 4
            rateOf <- pure $ \r -> case value r of
                Percentage p -> p
                _ -> 0
            let
                creditOn ctx profile day = do
                    a <-
                        assessed
                            ctx
                            [ CheckRegistration (checkFor RegistrationInactive)
                            , AssessInputCredit (mkId 10) (inputFor set profile day) at
                            ]
                    pure (taxAssessmentDeduction a)
            lastFirst <- lastDay first
            creditOn ctx2026 profile2026 lastFirst
                `shouldReturn` DeductionPartial (rateOf first) (Money JPY (floor (10000 * rateOf first)))
            creditOn ctx2026 profile2026 (firstDay second)
                `shouldReturn` DeductionPartial (rateOf second) (Money JPY (floor (10000 * rateOf second)))
            creditOn ctx2027 profile2027 (fromGregorian 2027 5 1)
                `shouldReturn` DeductionPartial (rateOf second) (Money JPY (floor (10000 * rateOf second)))
            creditOn ctx2030 profile2030 (dayBefore (firstDay fourth))
                `shouldReturn` DeductionPartial (rateOf third) (Money JPY (floor (10000 * rateOf third)))
            creditOn ctx2030 profile2030 (firstDay fourth)
                `shouldReturn` DeductionPartial (rateOf fourth) (Money JPY (floor (10000 * rateOf fourth)))
            rateOf third `shouldSatisfy` (\p -> rateOf second > p && p > rateOf fourth)
        it "does not credit after the transitional measure ends" $ do
            fourth <- bundledRule "consumption-tax.input-credit.transitional" 4
            end <- lastDay fourth
            profile <- individualProfile 2031
            a <-
                assessed
                    (taxContext set profile)
                    [ CheckRegistration (checkFor RegistrationInactive)
                    , AssessInputCredit (mkId 10) (inputFor set profile (dayAfter end)) at
                    ]
            taxAssessmentDeduction a `shouldBe` DeductionNotEligible
        it "needs review when the registration standing is unknown or unrecorded" $ do
            a <-
                assessed
                    ctx2026
                    [AssessInputCredit (mkId 10) (inputFor set profile2026 (fromGregorian 2026 5 1)) at]
            case taxAssessmentDeduction a of
                DeductionNeedsReview _ -> pure ()
                other -> expectationFailure (show other)
            needsReview a `shouldBe` True
        it "needs review when a precondition is unanswered, and does not credit when it is denied" $ do
            let
                unanswered =
                    (inputFor set profile2026 (fromGregorian 2026 5 1)) {taxAnswers = Just Map.empty}
                denied =
                    (inputFor set profile2026 (fromGregorian 2026 5 1)) {
                        taxAnswers =
                            Just
                                ( Map.insert
                                    (Condition "input-credit.qualified-invoice-saved")
                                    False
                                    (yesAnswers set)
                                )
                        }
                registered = CheckRegistration (checkFor (RegistrationActive (fromGregorian 2023 10 1) Nothing))
            a <- assessed ctx2026 [registered, AssessInputCredit (mkId 10) unanswered at]
            case taxAssessmentDeduction a of
                DeductionNeedsReview _ -> pure ()
                other -> expectationFailure (show other)
            b <- assessed ctx2026 [registered, AssessInputCredit (mkId 10) denied at]
            taxAssessmentDeduction b `shouldBe` DeductionNotEligible
        it "does not apply the transitional measure to the part over the cap read from the rule" $ do
            cap <- bundledRule "consumption-tax.input-credit.transitional-cap" 2
            limit <- case value cap of
                AmountCap m -> pure m
                other -> fail (show other)
            let
                over =
                    (inputFor set profile2027 (fromGregorian 2027 5 1)) {
                        taxSupplierTotal = Just (Money JPY (minor limit + 110000))
                        }
                straddling =
                    (inputFor set profile2027 (fromGregorian 2027 5 1)) {
                        taxSupplierTotal = Just (Money JPY (minor limit + 55000))
                        }
                inactive = CheckRegistration (checkFor RegistrationInactive)
            a <- assessed ctx2027 [inactive, AssessInputCredit (mkId 10) over at]
            taxAssessmentDeduction a `shouldBe` DeductionNotEligible
            b <- assessed ctx2027 [inactive, AssessInputCredit (mkId 10) straddling at]
            case taxAssessmentDeduction b of
                DeductionPartial rate amount -> do
                    -- 税込 110,000 円のうち上限内は 55,000 円（半分）なので、割合も半分になる
                    second <- bundledRule "consumption-tax.input-credit.transitional" 2
                    case value second of
                        Percentage p -> rate `shouldBe` p / 2
                        other -> fail (show other)
                    amount `shouldSatisfy` (\(Money _ n) -> n > 0 && n < 10000)
                other -> expectationFailure (show other)
        it "needs review without the supplier total needed for the cap" $ do
            let
                input =
                    (inputFor set profile2027 (fromGregorian 2027 5 1)) {taxSupplierTotal = Nothing}
            a <-
                assessed
                    ctx2027
                    [CheckRegistration (checkFor RegistrationInactive), AssessInputCredit (mkId 10) input at]
            case taxAssessmentDeduction a of
                DeductionNeedsReview _ -> pure ()
                other -> expectationFailure (show other)
        it
            "does not credit under simplified taxation or for an exempt business, and needs review without a method"
            $ do
                let
                    input = inputFor set profile2026 (fromGregorian 2026 5 1)
                    registered = CheckRegistration (checkFor (RegistrationActive (fromGregorian 2023 10 1) Nothing))
                a <-
                    assessed
                        ctx2026 {methodOf = const (Just SimplifiedTaxation)}
                        [registered, AssessInputCredit (mkId 10) input at]
                taxAssessmentDeduction a `shouldBe` DeductionNotApplicable
                b <- assessed ctx2026 {methodOf = const Nothing} [registered, AssessInputCredit (mkId 10) input at]
                case taxAssessmentDeduction b of
                    DeductionNeedsReview _ -> pure ()
                    other -> expectationFailure (show other)
                let
                    exemptProfile = profile2026 {profileConsumptionTax = ExemptBusiness}
                c <-
                    assessed
                        (taxContext set exemptProfile)
                        [registered, AssessInputCredit (mkId 10) input at]
                taxAssessmentDeduction c `shouldBe` DeductionNotApplicable
                d <-
                    assessed
                        ctx2026 {methodOf = const (Just SpecialTwoTenths)}
                        [registered, AssessInputCredit (mkId 10) input at]
                taxAssessmentDeduction d `shouldBe` DeductionNotApplicable
        it "rejects a missing counterparty, a missing transaction day and a day outside the period" $ do
            let
                input = inputFor set profile2026 (fromGregorian 2026 5 1)
            decide ctx2026 (AssessInputCredit (mkId 10) input {taxCounterparty = Nothing} at) emptyTaxState
                `shouldBe` Left [MissingCounterparty]
            decide ctx2026 (AssessInputCredit (mkId 10) input {taxTransactionDay = Nothing} at) emptyTaxState
                `shouldBe` Left [MissingTransactionDay]
            decide
                ctx2026
                (AssessInputCredit (mkId 10) input {taxTransactionDay = Just (fromGregorian 2027 1 1)} at)
                emptyTaxState
                `shouldBe` Left [TransactionDayOutsidePeriod (fromGregorian 2027 1 1)]
        it "FR-TAX-014 reassessment keeps the earlier deduction assessment" $ do
            state <-
                either
                    (fail . show)
                    pure
                    ( runCommands
                        ctx2026
                        [ CheckRegistration (checkFor RegistrationInactive)
                        , AssessInputCredit (mkId 10) (inputFor set profile2026 (fromGregorian 2026 5 1)) at
                        , ReassessInputCredit
                            (mkId 11)
                            (mkId 10)
                            (inputFor set profile2026 (fromGregorian 2026 5 1))
                            at
                            (reason "登録状況を確かめ直した")
                        ]
                    )
            map taxAssessmentId (findTaxAssessmentsOf subject state) `shouldBe` [mkId 11, mkId 10]
            taxAssessmentStatus <$> findTaxAssessment (mkId 10) state
                `shouldBe` Just (Superseded (mkId 11) (reason "登録状況を確かめ直した"))
