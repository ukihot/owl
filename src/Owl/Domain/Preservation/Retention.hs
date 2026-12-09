{- | 保存期間の計算（設計書 6.20.5, FR-RET-*）。

起算日と年数は規則（'RetentionPeriod'）で決め、登録日からの固定年数では計算しない（FR-RET-001）。
所得税・法人税の保存義務と、消費税の仕入税額控除のための保存義務を別々に計算し、最も長いものを示す（FR-RET-003）。
判断に必要な値が欠ければ、計算できたものと欠けた理由の両方を返す（要確認）。
-}
module Owl.Domain.Preservation.Retention
    ( DocumentCategory (..)
    , RetentionInput (..)
    , RetentionComponent (..)
    , RetentionGap (..)
    , RetentionResult (..)
    , RetentionStatus (..)
    , retentionRuleFor
    , lossYearRule
    , consumptionTaxRule
    , calculateRetention
    , longestRetention
    , retentionStatus
    , retentionRefs
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , addGregorianYearsClip
    , fromGregorian
    , toGregorian
    )
import GHC.Generics (Generic)

import Owl.Domain.LegalRule
    ( LegalRule (..)
    , LegalRuleRef
    , PeriodBasis (..)
    , RuleGap
    , RuleId
    , RuleSet
    , RuleValue (..)
    , StartRule (..)
    , Subject (..)
    , TaxpayerType (..)
    , constantRuleId
    , ruleRef
    , selectRule
    )
import Owl.Domain.Shared.DateRange (DateRange, containsDay, rangeEnd, rangeStart)
import Owl.Domain.Taxpayer (Filing (..))


-- | 書類の区分（所得税法施行規則 63 条・102 条、法人税法施行規則 59 条の区分）。
data DocumentCategory
    = -- | 仕訳帳・総勘定元帳など、記帳が義務づけられた帳簿
      StatutoryBooks
    | -- | その他の帳簿
      OtherBooks
    | -- | 棚卸表・貸借対照表・損益計算書など決算に関して作成した書類
      FinancialStatements
    | -- | 現金預金取引等関係書類（領収書・預金通帳など）
      CashTransactionDocuments
    | -- | その他の書類（請求書・見積書・契約書・納品書など）
      OtherDocuments
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 保存期間の計算の入力。登録日（帳簿に記録した日時）は含めない（FR-RET-001）。

基準日は、帳簿なら閉鎖の日、書類なら作成又は受領の日。
-}
data RetentionInput = RetentionInput
    { retentionTaxpayer :: TaxpayerType
    , retentionFiling :: Filing
    , retentionCategory :: DocumentCategory
    , retentionBaseDay :: Maybe Day
    , retentionBusinessYear :: DateRange
    -- ^ 基準日の属する事業年度（個人は暦年）
    , retentionConsumptionTaxPeriod :: Maybe DateRange
    -- ^ 基準日の属する消費税の課税期間（免税事業者は 'Nothing'）
    , retentionDeductionClaimed :: Maybe Bool
    -- ^ 仕入税額控除の要件として保存するものか（分からなければ 'Nothing'）
    , retentionLossYear :: Maybe Bool
    -- ^ 法人の欠損金額が生じた事業年度か（分からなければ 'Nothing'）
    , retentionFilingExtension :: Int
    -- ^ 確定申告書の提出期限の延長の月数
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 一つの保存義務の保存期間。
data RetentionComponent = RetentionComponent
    { componentStart :: Day
    , componentUntil :: Day
    -- ^ 保存期限（この日を含む）
    , componentBasis :: LegalRuleRef
    }
    deriving stock (Data, Eq, Generic, Show)


data RetentionGap
    = BaseDayUnknown
    | BaseDayOutsidePeriod
    | RetentionRuleUnavailable RuleGap
    | DeductionUnknown
    | LossYearUnknown
    | UnexpectedRetentionValue RuleId
    deriving stock (Data, Eq, Generic, Show)


data RetentionResult = RetentionResult
    { retentionComponents :: [RetentionComponent]
    , retentionGaps :: [RetentionGap]
    }
    deriving stock (Data, Eq, Generic, Show)


-- | ある日における保存期間の状態。期限後も削除は自動で起こらない（'Expired' は削除できるかもしれないことを示すだけ）。
data RetentionStatus
    = Retaining Day
    | Expired Day
    | RetentionNeedsReview [RetentionGap]
    deriving stock (Data, Eq, Generic, Show)


-- | 所得税・法人税の保存義務の規則（納税者の種類・申告の種類・書類の区分で決まる）。
retentionRuleFor :: TaxpayerType -> Filing -> DocumentCategory -> RuleId
retentionRuleFor taxpayer filing category = constantRuleId $ case (taxpayer, filing, category) of
    (Corporation, _, _) -> "retention.corporation.books-documents"
    (IndividualBusiness, BlueReturn, StatutoryBooks) -> "retention.individual.blue.books"
    (IndividualBusiness, BlueReturn, OtherBooks) -> "retention.individual.blue.books"
    (IndividualBusiness, BlueReturn, FinancialStatements) -> "retention.individual.blue.financial-statements"
    (IndividualBusiness, BlueReturn, CashTransactionDocuments) -> "retention.individual.blue.cash-documents"
    (IndividualBusiness, BlueReturn, OtherDocuments) -> "retention.individual.blue.other-documents"
    (IndividualBusiness, WhiteReturn, StatutoryBooks) -> "retention.individual.white.statutory-books"
    (IndividualBusiness, WhiteReturn, OtherBooks) -> "retention.individual.white.other-books"
    (IndividualBusiness, WhiteReturn, _) -> "retention.individual.white.documents"


-- | 欠損金額が生じた事業年度の帳簿書類（法人）。
lossYearRule :: RuleId
lossYearRule = constantRuleId "retention.corporation.loss-year"


-- | 消費税の仕入税額控除の要件として保存する帳簿・請求書等。
consumptionTaxRule :: RuleId
consumptionTaxRule = constantRuleId "retention.consumption-tax.input-credit"


calculateRetention :: RuleSet -> RetentionInput -> RetentionResult
calculateRetention set input = case retentionBaseDay input of
    Nothing -> RetentionResult [] [BaseDayUnknown]
    Just base
        | not (containsDay (retentionBusinessYear input) base) -> RetentionResult [] [BaseDayOutsidePeriod]
        | otherwise ->
            collect
                ( component
                    base
                    base
                    (retentionRuleFor (retentionTaxpayer input) (retentionFiling input) (retentionCategory input))
                    : lossYear base
                        <> consumption base
                )
    where
        subject = Subject (Just (retentionTaxpayer input)) Nothing Nothing
        lossYear base = case (retentionTaxpayer input, retentionLossYear input) of
            (Corporation, Just True) -> [component base (rangeStart (retentionBusinessYear input)) lossYearRule]
            (Corporation, Nothing) -> [Left LossYearUnknown]
            _ -> []
        consumption base = case retentionConsumptionTaxPeriod input of
            Just period
                | retentionCategory input `elem` [StatutoryBooks, CashTransactionDocuments, OtherDocuments] ->
                    case retentionDeductionClaimed input of
                        Just True
                            | containsDay period base -> [component base base consumptionTaxRule]
                            | otherwise -> [Left BaseDayOutsidePeriod]
                        Just False -> []
                        Nothing -> [Left DeductionUnknown]
            _ -> []
        -- 規則を評価日で選び、起算日と期限を求める
        component base on i = case selectRule set i subject on of
            Left gap -> Left (RetentionRuleUnavailable gap)
            Right rule -> case value rule of
                RetentionPeriod start years ->
                    let
                        from = startDay start base
                    in
                        Right
                            ( RetentionComponent
                                from
                                (addDays (-1) (addGregorianYearsClip (fromIntegral years) from))
                                (ruleRef rule)
                            )
                _ -> Left (UnexpectedRetentionValue i)
        startDay start base = case start of
            DayAfterInNextYear m d ->
                let
                    (y, _, _) = toGregorian base
                in
                    addDays 1 (fromGregorian (y + 1) m d)
            MonthsAfterPeriodEnd basis n withExtension ->
                addGregorianMonthsClip
                    (fromIntegral (n + if withExtension then retentionFilingExtension input else 0))
                    (addDays 1 (rangeEnd (periodOf basis)))
        periodOf = \case
            BusinessYear -> retentionBusinessYear input
            ConsumptionTaxPeriod -> fromMaybe (retentionBusinessYear input) (retentionConsumptionTaxPeriod input)
        collect results = RetentionResult [c | Right c <- results] [g | Left g <- results]


-- | 最も長い保存義務（FR-RET-003）。
longestRetention :: RetentionResult -> Maybe RetentionComponent
longestRetention = listToMaybe . sortOn (Down . componentUntil) . retentionComponents


-- | ある日の状態。欠けた値・規則があれば、計算できた期限に関わらず要確認。
retentionStatus :: Day -> RetentionResult -> RetentionStatus
retentionStatus today result = case (retentionGaps result, longestRetention result) of
    (gaps@(_ : _), _) -> RetentionNeedsReview gaps
    ([], Nothing) -> RetentionNeedsReview []
    ([], Just longest)
        | today <= componentUntil longest -> Retaining (componentUntil longest)
        | otherwise -> Expired (componentUntil longest)


retentionRefs :: RetentionResult -> [LegalRuleRef]
retentionRefs = map componentBasis . retentionComponents
