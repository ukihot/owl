{- | 納税者（設計書 6.18, FR-TXP-001〜004, TP1〜TP5）。

計算方式の評価は同梱の規則のデータ（@rules/jp@）で行い、2 割特例・3 割特例の境界日は規則から読む。
-}
module Owl.Domain.TaxpayerSpec (spec) where

import Data.Either (isLeft)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll, (===))

import Data.Map.Strict qualified as Map

import Owl.Domain.LegalRule hiding (applyEvent, decide)
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Owl.Domain.Taxpayer
import Support.Fixtures (mkId, reason)
import Support.Rules
import Support.TaxpayerFixtures


-- | 規則の前提にすべて「はい」と答えた回答。
allYes :: RuleSet -> MethodAnswers
allYes set = Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r]


txpContext :: RuleSet -> TaxpayerContext
txpContext set =
    TaxpayerContext
        { fiscalYearExists = const True
        , adoptedRuleSet = \v -> if v == ruleSetVersion set then Just set else Nothing
        , evidenceExists = const True
        }


registered :: RuleSet -> TaxpayerState
registered set =
    either (const emptyTaxpayers) (foldl' applyEvent emptyTaxpayers) $
        decide (txpContext set) (RegisterTaxpayer (mkId 1) (TaxpayerInput "山田太郎" Nothing JP)) emptyTaxpayers


run :: RuleSet -> [TaxpayerCommand] -> TaxpayerState -> Either [TaxpayerError] TaxpayerState
run set commands s0 = foldl' step (Right s0) commands
    where
        step acc c = acc >>= \s -> foldl' applyEvent s <$> decide (txpContext set) c s


isEligible, isNotEligible, isReview :: MethodEligibility -> Bool
isEligible = \case Eligible _ _ -> True; _ -> False
isNotEligible = \case NotEligible _ _ -> True; _ -> False
isReview = \case MethodNeedsReview _ _ -> True; _ -> False


-- | 末日が d の法人の 1 年の課税期間。
corporateEndingOn :: MonadFail m => Day -> m PeriodProfile
corporateEndingOn d =
    let
        (y, m, dd) = toGregorian d
    in
        corporateProfile "CP" (succ (fromGregorian (y - 1) m dd)) d


-- | 初日が d の法人の 1 年の課税期間。
corporateStartingOn :: MonadFail m => Day -> m PeriodProfile
corporateStartingOn d =
    let
        (y, m, dd) = toGregorian d
    in
        corporateProfile "CP" d (pred (fromGregorian (y + 1) m dd))


spec :: Spec
spec = do
    describe "6.18.5 FR-TXP-004 2割特例の適用期間の境界（規則のデータから読む）" $ do
        it "is eligible for a corporate period ending on the last day of the 2割特例" $ do
            set <- bundledRules
            lastD <- lastDay =<< bundledRule "consumption-tax.special-two-tenths" 1
            p <- corporateEndingOn lastD
            assessMethod set p (allYes set) SpecialTwoTenths `shouldSatisfy` isEligible
        it "is not eligible for a corporate period starting the day after the last day" $ do
            set <- bundledRules
            lastD <- lastDay =<< bundledRule "consumption-tax.special-two-tenths" 1
            p <- corporateStartingOn (dayAfter lastD)
            assessMethod set p (allYes set) SpecialTwoTenths `shouldSatisfy` \case
                NotEligible _ unmet -> any (\case OutsideApplicablePeriod _ -> True; _ -> False) unmet
                _ -> False
        it "is eligible for a period ending on the first day and not for the period ending the day before" $ do
            set <- bundledRules
            firstD <- firstDay <$> bundledRule "consumption-tax.special-two-tenths" 1
            onFirst <- corporateEndingOn firstD
            previous <- corporateEndingOn (dayBefore firstD)
            assessMethod set onFirst (allYes set) SpecialTwoTenths `shouldSatisfy` isEligible
            assessMethod set previous (allYes set) SpecialTwoTenths `shouldSatisfy` isNotEligible

    describe "6.18.5 FR-TXP-004 3割特例（個人事業者だけ）" $ do
        it "is eligible for the individual year starting on its first day, and not for the year before" $ do
            set <- bundledRules
            three <- bundledRule "consumption-tax.special-three-tenths" 1
            let
                (y, _, _) = toGregorian (firstDay three)
            current <- individualProfile y
            previous <- individualProfile (y - 1)
            assessMethod set current (allYes set) SpecialThreeTenths `shouldSatisfy` isEligible
            assessMethod set previous (allYes set) SpecialThreeTenths `shouldSatisfy` \case
                NotEligible _ unmet -> any (\case OutsideApplicablePeriod _ -> True; _ -> False) unmet
                _ -> False
        it "is not eligible for the individual year after its last day" $ do
            set <- bundledRules
            lastD <- lastDay =<< bundledRule "consumption-tax.special-three-tenths" 1
            let
                (y, _, _) = toGregorian (dayAfter lastD)
            later <- individualProfile y
            assessMethod set later (allYes set) SpecialThreeTenths `shouldSatisfy` isNotEligible
        it "is not eligible for a corporation inside the period (NotForTaxpayerType)" $ do
            set <- bundledRules
            three <- bundledRule "consumption-tax.special-three-tenths" 1
            p <- corporateStartingOn (firstDay three)
            assessMethod set p (allYes set) SpecialThreeTenths `shouldSatisfy` \case
                NotEligible _ unmet -> any (\case NotForTaxpayerType _ -> True; _ -> False) unmet
                _ -> False
        it "records the rules it used in every result (FR-RUL-006)" $ do
            set <- bundledRules
            three <- bundledRule "consumption-tax.special-three-tenths" 1
            let
                (y, _, _) = toGregorian (firstDay three)
            p <- individualProfile y
            case assessMethod set p (allYes set) SpecialThreeTenths of
                Eligible refs _ -> refs `shouldContain` [ruleRef three]
                other -> expectationFailure (show other)

    describe "FR-TXP-004 判断できない条件・満たさない条件" $ do
        it "needs review when the base-period taxable sales are unknown" $ do
            set <- bundledRules
            p <- individualProfile 2026
            assessMethod set p {profileBaseTaxableSales = Nothing} (allYes set) SpecialTwoTenths `shouldSatisfy` \case
                MethodNeedsReview _ xs -> BaseTaxableSalesUnknown `elem` xs
                _ -> False
        it "is not eligible when the base-period taxable sales exceed the limit read from the rule" $ do
            set <- bundledRules
            limitRule <- bundledRule "consumption-tax.small-business.base-sales-limit" 1
            limit <- case value limitRule of
                Threshold m -> pure m
                other -> fail (show other)
            p <- individualProfile 2026
            assessMethod set p {profileBaseTaxableSales = Just limit} (allYes set) SpecialTwoTenths
                `shouldSatisfy` isEligible
            assessMethod
                set
                p {profileBaseTaxableSales = Just limit {minor = minor limit + 1}}
                (allYes set)
                SpecialTwoTenths
                `shouldSatisfy` isNotEligible
        it "needs review when a precondition is unanswered, and is not eligible when it is answered no" $ do
            set <- bundledRules
            p <- individualProfile 2026
            assessMethod set p Map.empty SpecialTwoTenths `shouldSatisfy` isReview
            assessMethod set p (Map.map (const False) (allYes set)) SpecialTwoTenths
                `shouldSatisfy` isNotEligible
        it "does not make an exempt business or an unregistered one eligible only by the period" $ do
            set <- bundledRules
            p <- individualProfile 2026
            assessMethod set p {profileConsumptionTax = ExemptBusiness} (allYes set) SpecialTwoTenths
                `shouldBe` NotEligible [] [ExemptForPeriod]
            assessMethod set p {profileInvoice = NotRegistered} (allYes set) SpecialTwoTenths `shouldSatisfy` \case
                NotEligible _ unmet -> InvoiceNotRegistered `elem` unmet
                _ -> False
        it "needs review when the rule set has no rule for the method (RuleGap)" $ do
            set <- bundledRules
            empty <- either (fail . show) pure (mkRuleSet (ruleSetVersion set) [])
            p <- individualProfile 2026
            assessMethod empty p (allYes set) SimplifiedTaxation `shouldSatisfy` isReview
        it "evaluates simplified taxation by the 50-million limit and the election" $ do
            set <- bundledRules
            p <- individualProfile 2026
            assessMethod set p (allYes set) SimplifiedTaxation `shouldSatisfy` isEligible
            assessMethod
                set
                p {profileBaseTaxableSales = Just (Money JPY 50000001)}
                (allYes set)
                SimplifiedTaxation
                `shouldSatisfy` isNotEligible
        it "keeps the general method always applicable to a taxable business" $ do
            set <- bundledRules
            p <- individualProfile 2026
            assessMethod set p Map.empty GeneralTaxation `shouldBe` Eligible [] []

    describe "P-22 FR-TXP-004 不確かなものを適用可にしない" $ do
        set <- runIO bundledRules
        p <- runIO (individualProfile 2026)
        it "never reports eligible when the base-period sales or an answer is missing" $
            checkCoverage $
                forAll (elements [(b, a) | b <- [True, False], a <- [True, False]]) \(knownSales, answered) ->
                    let
                        input = if knownSales then p else p {profileBaseTaxableSales = Nothing}
                        answers = if answered then allYes set else Map.empty
                    in
                        cover 20 (knownSales && answered) "complete" $
                            cover 20 (not (knownSales && answered)) "incomplete" $
                                isEligible (assessMethod set input answers SpecialTwoTenths) === (knownSales && answered)

    describe "TP1〜TP3 FR-TXP-002 AC-075 課税期間ごとの属性" $ do
        it "TP1 rejects a period overlapping another period" $ do
            set <- bundledRules
            a <- individualProfile 2026
            b <- individualProfile 2026
            other <- periodId "TP2026B"
            run set [RecordPeriodProfile a, RecordPeriodProfile b {profilePeriod = other}] (registered set)
                `shouldSatisfy` \case
                    Left es -> OverlappingTaxPeriod (profilePeriod a) `elem` es
                    Right _ -> False
        it
            "rejects an individual period that is not a calendar year, and a filing extension for an individual"
            $ do
                set <- bundledRules
                p <- individualProfile 2026
                short <- rangeOf (fromGregorian 2026 1 1) (fromGregorian 2026 6 30)
                run set [RecordPeriodProfile p {profileRange = short}] (registered set)
                    `shouldBe` Left [IndividualPeriodNotCalendarYear (profilePeriod p)]
                run set [RecordPeriodProfile p {profileFilingExtension = 1}] (registered set)
                    `shouldBe` Left [ExtensionForIndividual (profilePeriod p)]
        it "rejects a rule set the book has not adopted (TP5)" $ do
            set <- bundledRules
            p <- individualProfile 2026
            other <- maybe (fail "version") pure (mkRuleSetVersion "other")
            run set [RecordPeriodProfile p {profileRules = other}] (registered set)
                `shouldBe` Left [RuleSetNotAdopted other]
        it "rejects recording a profile before the taxpayer is registered" $ do
            set <- bundledRules
            p <- individualProfile 2026
            run set [RecordPeriodProfile p] emptyTaxpayers `shouldBe` Left [TaxpayerNotRegistered]
        it "TP2 keeps the earlier record when a profile is corrected" $ do
            set <- bundledRules
            p <- individualProfile 2026
            let
                corrected = p {profileFiling = WhiteReturn}
            state <-
                either
                    (fail . show)
                    pure
                    (run set [RecordPeriodProfile p, CorrectPeriodProfile corrected (reason "申告の種類の誤り")] (registered set))
            taxpayer <- maybe (fail "taxpayer") pure (findTaxpayer state)
            map recordedProfile (profileHistory (profilePeriod p) taxpayer) `shouldBe` [corrected, p]
            findProfile (profilePeriod p) taxpayer `shouldBe` Just corrected
        it "rejects a correction that changes nothing" $ do
            set <- bundledRules
            p <- individualProfile 2026
            run set [RecordPeriodProfile p, CorrectPeriodProfile p (reason "同じ")] (registered set)
                `shouldBe` Left [ProfileUnchanged (profilePeriod p)]
        it "TP3 answers by the period containing the date, not by the latest period" $ do
            set <- bundledRules
            a <- individualProfile 2026
            b <- individualProfile 2027
            state <-
                either
                    (fail . show)
                    pure
                    ( run
                        set
                        [RecordPeriodProfile a, RecordPeriodProfile b {profileFiling = WhiteReturn}]
                        (registered set)
                    )
            taxpayer <- maybe (fail "taxpayer") pure (findTaxpayer state)
            profileFiling <$> findProfileOn (fromGregorian 2026 6 1) taxpayer `shouldBe` Just BlueReturn
            profileFiling <$> findProfileOn (fromGregorian 2027 6 1) taxpayer `shouldBe` Just WhiteReturn
            findProfileOn (fromGregorian 2025 6 1) taxpayer `shouldBe` Nothing

    describe "TP4 FR-TXP-003 AC-075 計算方式の履歴" $ do
        it "records the selection with its evaluation and keeps it when the profile is corrected later" $ do
            set <- bundledRules
            p <- individualProfile 2026
            let
                selection = MethodSelection SpecialTwoTenths (allYes set) Nothing Nothing
            state <-
                either (fail . show) pure $
                    run
                        set
                        [ RecordPeriodProfile p
                        , SelectConsumptionTaxMethod (profilePeriod p) selection
                        , CorrectPeriodProfile p {profileBaseTaxableSales = Just (Money JPY 20000000)} (reason "基準期間の売上の訂正")
                        ]
                        (registered set)
            taxpayer <- maybe (fail "taxpayer") pure (findTaxpayer state)
            case methodHistory (profilePeriod p) taxpayer of
                [m] -> do
                    selectedMethod (methodSelection m) `shouldBe` SpecialTwoTenths
                    methodEligibility m `shouldSatisfy` isEligible
                    methodRules m `shouldBe` ruleSetVersion set
                other -> expectationFailure (show other)
        it "rejects a method for an unknown period and a missing election document" $ do
            set <- bundledRules
            p <- individualProfile 2026
            let
                selection = MethodSelection SimplifiedTaxation Map.empty Nothing (Just (mkId 9))
                noEvidence = (txpContext set) {evidenceExists = const False}
            run set [SelectConsumptionTaxMethod (profilePeriod p) selection] (registered set)
                `shouldSatisfy` isLeft
            state <- either (fail . show) pure (run set [RecordPeriodProfile p] (registered set))
            decide noEvidence (SelectConsumptionTaxMethod (profilePeriod p) selection) state
                `shouldBe` Left [ElectionEvidenceNotFound (mkId 9)]
        it "rejects registering the taxpayer twice and a blank legal name" $ do
            set <- bundledRules
            decide (txpContext set) (RegisterTaxpayer (mkId 2) (TaxpayerInput "x" Nothing JP)) (registered set)
                `shouldBe` Left [TaxpayerAlreadyRegistered (mkId 1)]
            decide (txpContext set) (RegisterTaxpayer (mkId 1) (TaxpayerInput " " (Just "") JP)) emptyTaxpayers
                `shouldBe` Left [BlankLegalName, BlankBusinessName]
