{- | 保存期間の計算（設計書 6.20.5, FR-RET-001〜005）。同梱の規則のデータ（@rules/jp@）を使う。

期待する起算日と期限は、規則の出典の条文（所得税法施行規則 63 条 4 項・102 条、法人税法施行規則 59 条、
消費税法施行令 50 条 1 項）から求めた値である。規則の適用期間の境界日は規則のデータから読む。
-}
module Owl.Domain.Preservation.RetentionSpec (spec) where

import Data.Time.Calendar (Day, addDays, fromGregorian, toGregorian)
import Test.Hspec
import Test.QuickCheck (checkCoverage, choose, cover, forAll, (===))

import Owl.Domain.LegalRule
import Owl.Domain.Preservation.Retention
import Owl.Domain.Shared.DateRange (DateRange)
import Owl.Domain.Taxpayer (Filing (..))
import Support.Fixtures (day)
import Support.Rules
import Support.TaxpayerFixtures (calendarYear, rangeOf)


individual :: DateRange -> DocumentCategory -> Day -> RetentionInput
individual year category base =
    RetentionInput
        { retentionTaxpayer = IndividualBusiness
        , retentionFiling = BlueReturn
        , retentionCategory = category
        , retentionBaseDay = Just base
        , retentionBusinessYear = year
        , retentionConsumptionTaxPeriod = Nothing
        , retentionDeductionClaimed = Nothing
        , retentionLossYear = Nothing
        , retentionFilingExtension = 0
        }


spans :: RetentionResult -> [(Day, Day)]
spans = map (\c -> (componentStart c, componentUntil c)) . retentionComponents


untilOf :: RetentionResult -> Maybe Day
untilOf = fmap componentUntil . longestRetention


spec :: Spec
spec = do
    set <- runIO bundledRules
    y2026 <- runIO (calendarYear 2026)
    fy <- runIO (rangeOf (day 2026 4 1) (day 2027 3 31))

    describe "FR-RET-001 AC-077 起算日は規則で決まり、登録日からは数えない（個人：翌年 3 月 15 日の翌日）" $ do
        it "keeps blue-return books for 7 years from 16 March of the next year" $
            spans (calculateRetention set (individual y2026 StatutoryBooks (day 2026 12 31)))
                `shouldBe` [(day 2027 3 16, day 2034 3 15)]
        it "keeps blue-return cash documents for 7 years and other documents for 5 years (63 条 1 項)" $ do
            spans (calculateRetention set (individual y2026 CashTransactionDocuments (day 2026 5 10)))
                `shouldBe` [(day 2027 3 16, day 2034 3 15)]
            spans (calculateRetention set (individual y2026 OtherDocuments (day 2026 5 10)))
                `shouldBe` [(day 2027 3 16, day 2032 3 15)]
        it
            "keeps white-return statutory books for 7 years and other books and documents for 5 years (102 条)"
            $ do
                let
                    white c = (individual y2026 c (day 2026 5 10)) {retentionFiling = WhiteReturn}
                untilOf (calculateRetention set (white StatutoryBooks)) `shouldBe` Just (day 2034 3 15)
                untilOf (calculateRetention set (white OtherBooks)) `shouldBe` Just (day 2032 3 15)
                untilOf (calculateRetention set (white OtherDocuments)) `shouldBe` Just (day 2032 3 15)
        it "P-24 does not depend on the day within the year (no registration date is an input)" $
            checkCoverage $
                forAll (choose (0, 364)) \offset ->
                    let
                        base = addDays offset (day 2026 1 1)
                    in
                        cover 5 (offset < 30) "early in the year" $
                            cover 5 (offset > 330) "late in the year" $
                                spans (calculateRetention set (individual y2026 StatutoryBooks base))
                                    === [(day 2027 3 16, day 2034 3 15)]

    describe "FR-RET-001 法人：確定申告書の提出期限の翌日から" $ do
        let
            corporate base =
                (individual fy StatutoryBooks base)
                    { retentionTaxpayer = Corporation
                    , retentionLossYear = Just False
                    }
        it "starts the day after two months from the end of the business year" $
            spans (calculateRetention set (corporate (day 2026 10 1)))
                `shouldBe` [(day 2027 6 1, day 2034 5 31)]
        it "adds the months of a filing-deadline extension" $
            spans (calculateRetention set (corporate (day 2026 10 1)) {retentionFilingExtension = 1})
                `shouldBe` [(day 2027 7 1, day 2034 6 30)]
        it "keeps a loss year for 10 years (FR-RET-003: the longest obligation wins)" $ do
            let
                result = calculateRetention set (corporate (day 2026 10 1)) {retentionLossYear = Just True}
            length (retentionComponents result) `shouldBe` 2
            untilOf result `shouldBe` Just (day 2037 5 31)
        it "needs review when it is unknown whether the year has a loss" $
            retentionGaps (calculateRetention set (corporate (day 2026 10 1)) {retentionLossYear = Nothing})
                `shouldBe` [LossYearUnknown]

    describe "FR-RET-003 仕入税額控除の要件として保存する書類（消費税法施行令 50 条 1 項）" $ do
        let
            taxed claimed =
                (individual y2026 OtherDocuments (day 2026 5 10))
                    { retentionConsumptionTaxPeriod = Just y2026
                    , retentionDeductionClaimed = claimed
                    }
        it "adds 7 years from two months after the taxable period and takes the longest" $ do
            let
                result = calculateRetention set (taxed (Just True))
            spans result `shouldBe` [(day 2027 3 16, day 2032 3 15), (day 2027 3 1, day 2034 2 28)]
            untilOf result `shouldBe` Just (day 2034 2 28)
        it "does not add it when no deduction is claimed, and needs review when unknown" $ do
            untilOf (calculateRetention set (taxed (Just False))) `shouldBe` Just (day 2032 3 15)
            retentionGaps (calculateRetention set (taxed Nothing)) `shouldBe` [DeductionUnknown]
        it "does not add it for financial statements" $
            spans (calculateRetention set (taxed (Just True)) {retentionCategory = FinancialStatements})
                `shouldBe` [(day 2027 3 16, day 2034 3 15)]

    describe "FR-RET-002 判断できない入力・規則" $ do
        it "needs review without the base day or with a base day outside the period" $ do
            retentionGaps
                (calculateRetention set (individual y2026 StatutoryBooks (day 2026 1 1)) {retentionBaseDay = Nothing})
                `shouldBe` [BaseDayUnknown]
            retentionGaps (calculateRetention set (individual y2026 StatutoryBooks (day 2027 1 1)))
                `shouldBe` [BaseDayOutsidePeriod]
        it "needs review on the day before the first day of the rule, and computes on the first day" $ do
            books <- bundledRule "retention.individual.blue.books" 1
            let
                first = firstDay books
                (y, _, _) = toGregorian first
            year <- calendarYear y
            previousYear <- calendarYear (y - 1)
            retentionStatus
                first
                (calculateRetention set (individual previousYear StatutoryBooks (dayBefore first)))
                `shouldSatisfy` \case
                    RetentionNeedsReview [RetentionRuleUnavailable (NoRuleFor _ _)] -> True
                    _ -> False
            retentionGaps (calculateRetention set (individual year StatutoryBooks first)) `shouldBe` []
        it "needs review with an empty rule set" $ do
            empty <- either (fail . show) pure (mkRuleSet (ruleSetVersion set) [])
            retentionStatus
                (day 2026 1 1)
                (calculateRetention empty (individual y2026 StatutoryBooks (day 2026 5 1)))
                `shouldSatisfy` \case RetentionNeedsReview _ -> True; _ -> False

    describe "FR-RET-004 AC-077 期限は状態として示すだけで、削除は起こさない" $ do
        let
            result = calculateRetention set (individual y2026 StatutoryBooks (day 2026 5 1))
        it "is retaining on the last day and expired the day after" $ do
            retentionStatus (day 2034 3 15) result `shouldBe` Retaining (day 2034 3 15)
            retentionStatus (day 2034 3 16) result `shouldBe` Expired (day 2034 3 15)
        it "records the rule of each component (FR-RUL-006)" $ do
            books <- bundledRule "retention.individual.blue.books" 1
            retentionRefs result `shouldBe` [ruleRef books]

    describe "P-23 FR-RUL-004 規則の新しい版を足しても過去の計算は変わらない" $
        it "keeps the result for a past base day after adding a later version" $ do
            books <- bundledRule "retention.individual.blue.books" 1
            later <- maybe (fail "version") pure (mkRuleVersion 2)
            let
                amended =
                    books
                        { ruleVersion = later
                        , effective = (effective books) {appliesFrom = fromGregorian 2030 1 1}
                        , value = RetentionPeriod (DayAfterInNextYear 3 15) 10
                        }
            extended <- either (fail . show) pure (mkRuleSet (ruleSetVersion set) (amended : ruleSetRules set))
            let
                input = individual y2026 StatutoryBooks (day 2026 5 1)
            calculateRetention extended input `shouldBe` calculateRetention set input
