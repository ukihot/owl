{- | 特定電磁的記録・優良な電子帳簿・青色申告特別控除の税務上の効果（T14-05）。

制度の区別（一次資料で確認、2026-12-19）：

* 特定電磁的記録（令和7年度改正、電子帳簿保存法第8条第5項、令和9年1月1日施行）の効果は、
  重加算税の10%加重措置の適用除外である。過少申告加算税の軽減ではない。
* 過少申告加算税の5%軽減は、優良な電子帳簿（同法第8条第4項）によるものである。
* 青色申告特別控除（租税特別措置法第25条の2）は、令和8年分までは最大65万円、
  令和9年分からは最大75万円で、区分の要件も変わる。

値は規則のデータから読み、前提への回答がなければ要確認にする。
保存措置の記録があるだけでは要件を満たしたことにはならない。
判定は専門家の保証や税務当局の認定ではない。
-}
module Domain.Tax.Measures
    ( MeasureResult (..)
    , MeasureAssessment (..)
    , heavyPenaltyExclusionRule
    , understatementReductionRule
    , assessHeavyPenaltyExclusion
    , assessUnderstatementReduction
    , assessBlueReturnDeduction
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.LegalRule
    ( Condition
    , LegalRule (..)
    , LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleId
    , RuleSet
    , RuleValue (..)
    , Subject (..)
    , TaxpayerType (..)
    , constantRuleId
    , ruleRef
    , selectRule
    , selectRuleOverlapping
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Money (Money)
import Domain.Taxpayer (Filing (..), PeriodProfile (..))


data MeasureResult
    = MeasureEligible
    | MeasureNotEligible
    | MeasureNeedsReview
    | MeasureNotApplicable
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data MeasureAssessment = MeasureAssessment {
    measureResult :: MeasureResult
    , measureRules :: [LegalRuleRef]
    -- ^ 使った規則（版・確認状態つき）
    , measureNotes :: [Text]
    , measureRate :: Maybe Rational
    -- ^ 軽減割合（過少申告加算税の軽減で記録する）
    , blueDeductionAmount :: Maybe Money
    -- ^ 到達可能な青色申告特別控除の額
    }
    deriving stock (Data, Eq, Generic, Show)


heavyPenaltyExclusionRule :: RuleId
heavyPenaltyExclusionRule = constantRuleId "specified-record.heavy-penalty-exclusion"


understatementReductionRule :: RuleId
understatementReductionRule = constantRuleId "excellent-books.understatement-reduction"


blueMaximumRule :: RuleId
blueMaximumRule = constantRuleId "blue-return.special-deduction.maximum"


blueStandardRule :: RuleId
blueStandardRule = constantRuleId "blue-return.special-deduction.standard"


blueBasicRule :: RuleId
blueBasicRule = constantRuleId "blue-return.special-deduction.basic"


subjectOf :: PeriodProfile -> Subject
subjectOf profile = Subject (Just (profileTaxpayerType profile)) Nothing Nothing


-- | 前提への回答の状態：否認あり／未回答あり／全て肯定。
data Answers = Denied | Unanswered | AllYes


answersOf :: Map Condition Bool -> LegalRule -> Answers
answersOf answers rule
    | any (\c -> Map.lookup c answers == Just False) (preconditions rule) = Denied
    | any (\c -> isNothing (Map.lookup c answers)) (preconditions rule) = Unanswered
    | otherwise = AllYes


assessment :: MeasureResult -> [LegalRuleRef] -> [Text] -> MeasureAssessment
assessment result refs notes = MeasureAssessment result refs notes Nothing Nothing


{- | 特定電磁的記録による重加算税の加重措置の適用除外の対象か。
第二引数は 'SpecifiedRecordSystem' の保存措置記録があるかどうか。
記録がなければ、システムがあっても要確認にする。
-}
assessHeavyPenaltyExclusion
    :: RuleSet -> PeriodProfile -> Bool -> Map Condition Bool -> MeasureAssessment
assessHeavyPenaltyExclusion set profile recorded answers =
    case selectRuleOverlapping
        set
        heavyPenaltyExclusionRule
        (subjectOf profile)
        (rangeStart (profileRange profile))
        (rangeEnd (profileRange profile)) of
        Left _ ->
            assessment
                MeasureNeedsReview
                []
                ["この課税期間に適用される規則を選べない（施行日・適用開始の確認が要る）"]
        Right rule
            | not recorded ->
                assessment
                    MeasureNeedsReview
                    [ruleRef rule]
                    ["特定電磁的記録の保存措置の記録がない"]
            | otherwise -> case answersOf answers rule of
                Denied -> assessment MeasureNotEligible [ruleRef rule] []
                Unanswered ->
                    assessment MeasureNeedsReview [ruleRef rule] ["規則の前提への回答がない"]
                AllYes -> eligible rule
    where
        eligible rule
            | review rule == PrimarySourceChecked =
                assessment MeasureEligible [ruleRef rule] []
            | otherwise =
                assessment MeasureNeedsReview [ruleRef rule] ["下書きの規則による判定"]


-- | 優良な電子帳簿による過少申告加算税の軽減の対象か。軽減割合は規則から読む。
assessUnderstatementReduction
    :: RuleSet -> PeriodProfile -> Map Condition Bool -> MeasureAssessment
assessUnderstatementReduction set profile answers =
    case selectRule set understatementReductionRule (subjectOf profile) (rangeStart (profileRange profile)) of
        Left _ -> assessment MeasureNeedsReview [] ["この課税期間に適用される規則を選べない"]
        Right rule -> case answersOf answers rule of
            Denied -> assessment MeasureNotEligible [ruleRef rule] []
            Unanswered ->
                assessment MeasureNeedsReview [ruleRef rule] ["規則の前提への回答がない"]
            AllYes -> case value rule of
                Percentage rate
                    | review rule == PrimarySourceChecked ->
                        (assessment MeasureEligible [ruleRef rule] []) {measureRate = Just rate}
                    | otherwise ->
                        (assessment MeasureNeedsReview [ruleRef rule] ["下書きの規則による判定"]) {
                            measureRate = Just rate
                            }
                _ ->
                    assessment
                        MeasureNeedsReview
                        [ruleRef rule]
                        ["軽減の規則の値が割合でない"]


{- | 青色申告特別控除の到達可能区分。法人と白色申告には適用しない。
上の区分の前提が否認されれば下の区分を見て、未回答があれば要確認にする。
-}
assessBlueReturnDeduction
    :: RuleSet -> PeriodProfile -> Map Condition Bool -> MeasureAssessment
assessBlueReturnDeduction set profile answers
    | profileTaxpayerType profile /= IndividualBusiness =
        assessment MeasureNotApplicable [] ["青色申告特別控除は個人事業者の所得税の制度"]
    | profileFiling profile /= BlueReturn =
        assessment MeasureNotApplicable [] ["青色申告でない"]
    | otherwise = go [blueMaximumRule, blueStandardRule, blueBasicRule]
    where
        go [] = assessment MeasureNotEligible [] []
        go (i : rest) =
            case selectRule set i (subjectOf profile) (rangeStart (profileRange profile)) of
                Left _ -> assessment MeasureNeedsReview [] ["この課税期間に適用される規則を選べない"]
                Right rule -> case answersOf answers rule of
                    Denied -> go rest
                    Unanswered ->
                        assessment MeasureNeedsReview [ruleRef rule] ["規則の前提への回答がない"]
                    AllYes -> case value rule of
                        AmountCap amount
                            | review rule == PrimarySourceChecked ->
                                (assessment MeasureEligible [ruleRef rule] []) {
                                    blueDeductionAmount = Just amount
                                    }
                            | otherwise ->
                                (assessment MeasureNeedsReview [ruleRef rule] ["下書きの規則による判定"]) {
                                    blueDeductionAmount = Just amount
                                    }
                        _ ->
                            assessment
                                MeasureNeedsReview
                                [ruleRef rule]
                                ["控除の規則の値が金額でない"]
