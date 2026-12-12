{- | 期限エンジン（設計書 6.27, FR-DLN-*）。

申告・納付・届出・契約更新などの期限を、帳簿の状態（納税者の課税期間ごとの
属性と契約台帳）から根拠付きで導出する読み取り専用のドメイン。

法令上の期限日はコードに書かない。期限の規則は 'DeadlineRule' という
データとして入力され（将来は LegalRule の規則データから供給する）、
このモジュールは「規則 × 属性 → 期限」の導出だけを行う。
個人事業者でも法人でも同じ導出を使い、対象の絞り込みは規則側が持つ。
-}
module Domain.Deadline
    ( DeadlineCategory (..)
    , DueOffset (..)
    , DeadlineRule (..)
    , DeadlineSource (..)
    , Deadline (..)
    , validateRule
    , deriveTaxDeadlines
    , deriveContractDeadlines
    , deriveDeadlines
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , fromGregorian
    , gregorianMonthLength
    , toGregorian
    )
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Contract
    ( Contract
    , ContractId
    , contractContent
    , contractId
    , contractPayment
    , contractTitle
    , isActiveOn
    , noticeDeadline
    , paymentAmount
    , paymentDaysBetween
    , terminatedOn
    )
import Domain.LegalRule (TaxpayerType)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Money (Money)
import Domain.Taxpayer.Profile
    ( ConsumptionTaxStatus
    , PeriodProfile (..)
    , TaxPeriodId
    )


data DeadlineCategory
    = TaxFiling
    | TaxPayment
    | Notification
    | ContractNotice
    | ContractPayment
    | OtherDeadline
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


{- | 課税期間に対する期限の決め方。法令の値は規則データ側が持つ。

* 'MonthsAfterPeriodEnd' n：期間末日の n か月後の月の末日
  （例：法人税の申告期限は事業年度末から2か月以内、という規則を表せる）
* 'DaysAfterPeriodEnd' n：期間末日の n 日後
* 'MonthsAfterPeriodStart' n：期間開始日の n か月後の月の末日
  （例：中間申告のように期間の途中に来る期限）
-}
data DueOffset
    = MonthsAfterPeriodEnd Int
    | DaysAfterPeriodEnd Int
    | MonthsAfterPeriodStart Int
    deriving stock (Data, Eq, Generic, Show)


-- | 期限の規則。法令・制度に基づく値はここにデータとして入る。
data DeadlineRule = DeadlineRule {
    -- 規則の識別子（例：@income-tax.filing@）。根拠の表示に使う。
    ruleKey :: Text
    , ruleTitle :: Text
    , ruleCategory :: DeadlineCategory
    , ruleTaxpayers :: [TaxpayerType]
    -- ^ 対象の納税者の種類。空なら限定しない。
    , ruleConsumptionTax :: Maybe ConsumptionTaxStatus
    -- ^ 消費税の課税状態による限定。'Nothing' なら限定しない。
    , ruleOffset :: DueOffset
    , ruleUseFilingExtension :: Bool
    -- ^ 申告期限の延長（'profileFilingExtension'）を加えるか。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 期限の根拠。なぜその期限が自分に当てはまるかを示す。
data DeadlineSource
    = FromTaxRule Text TaxPeriodId
    | FromContract ContractId
    deriving stock (Data, Eq, Generic, Show)


data Deadline = Deadline {
    deadlineDueOn :: Day
    , deadlineTitle :: Text
    , deadlineCategory :: DeadlineCategory
    , deadlineSource :: DeadlineSource
    , deadlineAmount :: Maybe Money
    -- ^ 契約の支払予定など、金額が分かる場合。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則データの自己検証。空の識別子・題名と負のずらしを拒否する。
validateRule :: DeadlineRule -> [Text]
validateRule rule =
    ["規則の識別子が空" | T.null (T.strip (ruleKey rule))]
        <> ["規則の題名が空" | T.null (T.strip (ruleTitle rule))]
        <> ["期限のずらしが負" | offsetMonths (ruleOffset rule) < 0]
    where
        offsetMonths = \case
            MonthsAfterPeriodEnd n -> n
            DaysAfterPeriodEnd n -> n
            MonthsAfterPeriodStart n -> n


monthEndOf :: Day -> Day
monthEndOf day = fromGregorian y m (gregorianMonthLength y m)
    where
        (y, m, _) = toGregorian day


dueOn :: DeadlineRule -> PeriodProfile -> Day
dueOn rule profile = case ruleOffset rule of
    MonthsAfterPeriodEnd n -> monthEndOf (addGregorianMonthsClip (toInteger (n + extension)) (rangeEnd range))
    DaysAfterPeriodEnd n -> addDays (toInteger n) (rangeEnd range)
    MonthsAfterPeriodStart n -> monthEndOf (addGregorianMonthsClip (toInteger n) (rangeStart range))
    where
        range = profileRange profile
        extension = if ruleUseFilingExtension rule then profileFilingExtension profile else 0


appliesTo :: DeadlineRule -> PeriodProfile -> Bool
appliesTo rule profile =
    (null (ruleTaxpayers rule) || profileTaxpayerType profile `elem` ruleTaxpayers rule)
        && maybe True (== profileConsumptionTax profile) (ruleConsumptionTax rule)


{- | 課税期間ごとの属性と規則から税務系の期限を導出する。
期間 [from, until] に入る期限だけを、期限日の順に返す。
-}
deriveTaxDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Deadline]
deriveTaxDeadlines from until rules profiles =
    sortOn
        deadlineDueOn
        [ Deadline {
            deadlineDueOn = due
            , deadlineTitle = ruleTitle rule
            , deadlineCategory = ruleCategory rule
            , deadlineSource = FromTaxRule (ruleKey rule) (profilePeriod profile)
            , deadlineAmount = Nothing
            }
        | rule <- rules
        , null (validateRule rule)
        , profile <- profiles
        , appliesTo rule profile
        , let
            due = dueOn rule profile
        , from <= due && due <= until
        ]


{- | 契約台帳から、解約・更新の申出期限と支払予定日を導出する。
解約済みの契約からは導出しない。
-}
deriveContractDeadlines :: Day -> Day -> [Contract] -> [Deadline]
deriveContractDeadlines from until contracts =
    sortOn deadlineDueOn (noticeDeadlines <> paymentDeadlines)
    where
        live = filter (maybe True (from <) . terminatedOn) contracts
        noticeDeadlines =
            [ Deadline {
                deadlineDueOn = due
                , deadlineTitle = contractTitle (contractContent c) <> "（解約・更新の申出期限）"
                , deadlineCategory = ContractNotice
                , deadlineSource = FromContract (contractId c)
                , deadlineAmount = Nothing
                }
            | c <- live
            , Just due <- [noticeDeadline c]
            , from <= due && due <= until
            , isActiveOn due c
            ]
        paymentDeadlines =
            [ Deadline {
                deadlineDueOn = due
                , deadlineTitle = contractTitle (contractContent c) <> "（支払予定）"
                , deadlineCategory = ContractPayment
                , deadlineSource = FromContract (contractId c)
                , deadlineAmount = fmap paymentAmount (contractPayment (contractContent c))
                }
            | c <- live
            , due <- paymentDaysBetween from until c
            ]


-- | 税務系と契約系を合わせて期限日の順に返す。
deriveDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Contract] -> [Deadline]
deriveDeadlines from until rules profiles contracts =
    sortOn
        deadlineDueOn
        (deriveTaxDeadlines from until rules profiles <> deriveContractDeadlines from until contracts)
