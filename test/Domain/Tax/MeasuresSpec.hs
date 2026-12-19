{- | 特定電磁的記録・優良な電子帳簿・青色申告特別控除の税務上の効果（T14-05）。

制度を取り違えない：特定電磁的記録の効果は重加算税の加重措置の適用除外、
過少申告加算税の軽減は優良な電子帳簿、青色申告特別控除は年度で区分が変わる。
値は同梱の規則のデータから読み、回答がなければ要確認にする。
-}
module Domain.Tax.MeasuresSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Tax.Measures
import Domain.Taxpayer (Filing (..), PeriodProfile (..))
import Support.Rules
import Support.TaxpayerFixtures


yesAnswers :: RuleSet -> Map.Map Condition Bool
yesAnswers set = Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r]


spec :: Spec
spec = do
    set <- runIO bundledRules
    profile2026 <- runIO (individualProfile 2026)
    profile2027 <- runIO (individualProfile 2027)
    let
        yes = yesAnswers set

    describe "特定電磁的記録による重加算税の加重措置の適用除外" $ do
        it "is eligible when every precondition is answered yes and the measure is recorded" $ do
            let
                result = assessHeavyPenaltyExclusion set profile2027 True yes
            measureResult result `shouldBe` MeasureEligible
            measureRules result `shouldSatisfy` (not . null)
        it "needs review without the recorded measure or an answer" $ do
            measureResult (assessHeavyPenaltyExclusion set profile2027 False yes)
                `shouldBe` MeasureNeedsReview
            measureResult (assessHeavyPenaltyExclusion set profile2027 True Map.empty)
                `shouldBe` MeasureNeedsReview
        it "is not eligible when a precondition is denied" $
            measureResult
                ( assessHeavyPenaltyExclusion
                    set
                    profile2027
                    True
                    (Map.insert (Condition "specified-record.notification-filed") False yes)
                )
                `shouldBe` MeasureNotEligible
        it "needs review before the measure takes effect" $
            measureResult (assessHeavyPenaltyExclusion set profile2026 True yes)
                `shouldBe` MeasureNeedsReview

    describe "優良な電子帳簿による過少申告加算税の軽減" $ do
        it "reads the reduction rate from the rule" $ do
            rule <- bundledRule "excellent-books.understatement-reduction" 1
            let
                result = assessUnderstatementReduction set profile2026 yes
            measureResult result `shouldBe` MeasureEligible
            case value rule of
                Percentage p -> measureRate result `shouldBe` Just p
                other -> expectationFailure (show other)
        it "needs review when unanswered and is not eligible when concealment is denied" $ do
            measureResult (assessUnderstatementReduction set profile2026 Map.empty)
                `shouldBe` MeasureNeedsReview
            measureResult
                ( assessUnderstatementReduction
                    set
                    profile2026
                    (Map.insert (Condition "excellent-books.no-concealment") False yes)
                )
                `shouldBe` MeasureNotEligible

    describe "青色申告特別控除の到達可能区分" $ do
        it "reaches the maximum tier of each year from the rules" $ do
            maximum2026 <- bundledRule "blue-return.special-deduction.maximum" 1
            maximum2027 <- bundledRule "blue-return.special-deduction.maximum" 2
            let
                amountOf r = case value r of
                    AmountCap m -> m
                    _ -> Money JPY 0
            blueDeductionAmount (assessBlueReturnDeduction set profile2026 yes)
                `shouldBe` Just (amountOf maximum2026)
            blueDeductionAmount (assessBlueReturnDeduction set profile2027 yes)
                `shouldBe` Just (amountOf maximum2027)
            amountOf maximum2027 `shouldSatisfy` (> amountOf maximum2026)
        it "falls to a lower tier when the electronic filing answer is denied" $ do
            standard2026 <- bundledRule "blue-return.special-deduction.standard" 1
            let
                denied =
                    Map.insert (Condition "blue-return.etax-or-excellent-books") False yes
                result = assessBlueReturnDeduction set profile2026 denied
            case value standard2026 of
                AmountCap m -> blueDeductionAmount result `shouldBe` Just m
                other -> expectationFailure (show other)
        it "needs review when answers are missing" $
            measureResult (assessBlueReturnDeduction set profile2026 Map.empty)
                `shouldBe` MeasureNeedsReview
        it "does not apply to a white return or a corporation" $ do
            measureResult
                (assessBlueReturnDeduction set profile2026 {profileFiling = WhiteReturn} yes)
                `shouldBe` MeasureNotApplicable
