module Domain.DeadlineSpec (spec) where

import Data.Maybe (fromJust)
import Test.Hspec

import Domain.Contract
import Domain.Deadline
import Domain.LegalRule (TaxpayerType (..), mkRuleSetVersion)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.DateRange (mkDateRange)
import Domain.Taxpayer.Profile
import Support.Fixtures


profile :: TaxpayerType -> ConsumptionTaxStatus -> PeriodProfile
profile taxpayerType consumption =
    PeriodProfile
        { profilePeriod = fromJust (mkTaxPeriodId "TP2026")
        , profileRange = fromJust (mkDateRange (day 2026 4 1) (day 2027 3 31))
        , profileTaxpayerType = taxpayerType
        , profileFiling = BlueReturn
        , profileConsumptionTax = consumption
        , profileInvoice = NotRegistered
        , profileFiscalYear = FiscalYearId "FY2026-04"
        , profileRules = fromJust (mkRuleSetVersion "jp-2026.12")
        , profileBaseTaxableSales = Nothing
        , profileBaseSales = Nothing
        , profileFilingExtension = 0
        }


corpProfile :: PeriodProfile
corpProfile = profile Corporation TaxableBusiness


individualProfile :: PeriodProfile
individualProfile =
    (profile IndividualBusiness ExemptBusiness)
        { profileRange = fromJust (mkDateRange (day 2026 1 1) (day 2026 12 31))
        }


corpFilingRule :: DeadlineRule
corpFilingRule =
    DeadlineRule
        { ruleKey = "corporation-tax.filing"
        , ruleTitle = "法人税の確定申告"
        , ruleCategory = TaxFiling
        , ruleTaxpayers = [Corporation]
        , ruleConsumptionTax = Nothing
        , ruleOffset = MonthsAfterPeriodEnd 2
        , ruleUseFilingExtension = True
        }


consumptionRule :: DeadlineRule
consumptionRule =
    DeadlineRule
        { ruleKey = "consumption-tax.filing"
        , ruleTitle = "消費税の確定申告"
        , ruleCategory = TaxFiling
        , ruleTaxpayers = []
        , ruleConsumptionTax = Just TaxableBusiness
        , ruleOffset = MonthsAfterPeriodEnd 2
        , ruleUseFilingExtension = False
        }


rentContract :: Contract
rentContract = case decide (ContractContext (const True)) (RegisterContract (mkId 1) input) emptyContracts of
    Right events -> maybe (error "not found") id (findContract (mkId 1) (foldl' applyEvent emptyContracts events))
    Left es -> error (show es)
    where
        input =
            ContractInput
                { contractTitle = "事務所の賃貸借"
                , contractKind = LeaseContract
                , contractCounterparty = Nothing
                , contractStartsOn = day 2026 4 1
                , contractEndsOn = Just (day 2028 3 31)
                , contractRenewal = AutoRenewal 24
                , contractNoticeDays = 90
                , contractPayment = Just (PaymentTerms (yen 120000) (BillingCycle 1) (day 2026 4 30))
                , contractNote = Nothing
                }


spec :: Spec
spec = do
    describe "deriveTaxDeadlines（FR-DLN-001）" $ do
        it "法人: 事業年度末の2か月後の月末が期限になる" $ do
            let
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [corpFilingRule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
            map deadlineSource result `shouldBe` [FromTaxRule "corporation-tax.filing" (profilePeriod corpProfile)]
        it "個人事業者には法人の規則が当てはまらない" $
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [corpFilingRule] [individualProfile]
                `shouldBe` []
        it "免税事業者には消費税の規則が当てはまらない" $
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [consumptionRule] [individualProfile]
                `shouldBe` []
        it "課税事業者には消費税の規則が当てはまる" $ do
            let
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [consumptionRule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
        it "申告期限の延長月数が加わる" $ do
            let
                extended = corpProfile {profileFilingExtension = 1}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [corpFilingRule] [extended]
            map deadlineDueOn result `shouldBe` [day 2027 6 30]
        it "延長を使わない規則には延長が加わらない" $ do
            let
                extended = corpProfile {profileFilingExtension = 1}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [consumptionRule] [extended]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
        it "期間の外の期限は含めない（境界は含む）" $ do
            deriveTaxDeadlines (day 2027 6 1) (day 2027 12 31) [corpFilingRule] [corpProfile]
                `shouldBe` []
            map deadlineDueOn (deriveTaxDeadlines (day 2027 5 31) (day 2027 5 31) [corpFilingRule] [corpProfile])
                `shouldBe` [day 2027 5 31]
        it "DaysAfterPeriodEnd は期間末日からの日数で決まる" $ do
            let
                rule = corpFilingRule {ruleOffset = DaysAfterPeriodEnd 15, ruleUseFilingExtension = False}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [rule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 4 15]
        it "MonthsAfterPeriodStart は期間途中の期限を表せる" $ do
            let
                rule = corpFilingRule {ruleOffset = MonthsAfterPeriodStart 8, ruleUseFilingExtension = False}
                result = deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [rule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2026 12 31]
        it "不正な規則（空の識別子・負のずらし）は導出に使わない" $ do
            let
                bad1 = corpFilingRule {ruleKey = ""}
                bad2 = corpFilingRule {ruleOffset = MonthsAfterPeriodEnd (-1)}
            validateRule bad1 `shouldNotBe` []
            validateRule bad2 `shouldNotBe` []
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [bad1, bad2] [corpProfile]
                `shouldBe` []
        it "複数の期限は期限日の順に並ぶ" $ do
            let
                early = corpFilingRule {ruleKey = "a.early", ruleOffset = MonthsAfterPeriodStart 2, ruleUseFilingExtension = False}
                result =
                    deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [corpFilingRule, early] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2026 6 30, day 2027 5 31]
    describe "deriveContractDeadlines（FR-DLN-002）" $ do
        it "申出期限と支払予定を導出する" $ do
            let
                result = deriveContractDeadlines (day 2027 12 1) (day 2028 1 31) [rentContract]
            map (\d -> (deadlineDueOn d, deadlineCategory d)) result
                `shouldBe` [ (day 2027 12 30, ContractPayment)
                           , (day 2028 1 1, ContractNotice)
                           , (day 2028 1 30, ContractPayment)
                           ]
            map deadlineAmount result `shouldBe` [Just (yen 120000), Nothing, Just (yen 120000)]
        it "解約済みの契約からは導出しない" $ do
            let
                terminated = case decide (ContractContext (const True)) (TerminateContract (mkId 1) (day 2027 6 1) why) state of
                    Right events -> maybe (error "not found") id (findContract (mkId 1) (foldl' applyEvent state events))
                    Left es -> error (show es)
                state = foldl' applyEvent emptyContracts (either (error . show) id (decide (ContractContext (const True)) (RegisterContract (mkId 1) (contractContent rentContract)) emptyContracts))
            deriveContractDeadlines (day 2027 7 1) (day 2028 12 31) [terminated] `shouldBe` []
    describe "deriveDeadlines" $ do
        it "税務系と契約系を合わせて期限日の順に返す" $ do
            let
                result =
                    deriveDeadlines
                        (day 2027 5 1)
                        (day 2027 6 30)
                        [corpFilingRule]
                        [corpProfile]
                        [rentContract]
            map deadlineCategory result `shouldBe` [ContractPayment, TaxFiling, ContractPayment]
            map deadlineDueOn result `shouldBe` [day 2027 5 30, day 2027 5 31, day 2027 6 30]
