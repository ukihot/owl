{- | 適格請求書発行事業者の登録状況と適格請求書の記載事項（設計書 6.16.2・6.16.3、FR-TAX-010・011）。

登録番号の形式が正しいことと、その事業者が登録を受けていることは別の事実である。
公表サイト等への照会連携は作らず、利用者が確認した日時と参照元を記録する。
確認できない場合は 'StandingUnknown' で、登録済みとして扱わない。
-}
module Domain.Tax.Registration
    ( RegistrationCheckId
    , RegistrationStatus (..)
    , RegistrationCheck (..)
    , RegistrationStanding (..)
    , standingOn
    , InvoiceItem (..)
    , QualifiedInvoiceResult (..)
    , QualifiedInvoiceAssessment (..)
    , assessQualifiedInvoiceFields
    )
where

import Data.Data (Data)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Evidence (DocumentFields (..), TaxRateAmount (..))
import Domain.Master.Counterparty (CounterpartyId, mkInvoiceRegistrationNumber)
import Domain.Shared.Id (Id, Kind (KRegistrationCheck))
import Domain.Shared.Money (minor)


type RegistrationCheckId = Id 'KRegistrationCheck


-- | 公的情報で確かめた登録の状態。'RegistrationActive' は登録期間（終了日を含む）。
data RegistrationStatus
    = RegistrationUnknown
    | RegistrationActive Day (Maybe Day)
    | RegistrationInactive
    deriving stock (Data, Eq, Generic, Show)


-- | 登録状況の確認の記録。'checkFormatValid' は記録時にドメインが再計算する。
data RegistrationCheck = RegistrationCheck {
    checkId :: RegistrationCheckId
    , checkCounterparty :: CounterpartyId
    , checkNumber :: Text
    -- ^ 確かめた登録番号（記載のまま）
    , checkFormatValid :: Bool
    , checkStatus :: RegistrationStatus
    , checkCheckedAt :: UTCTime
    , checkSource :: Text
    -- ^ 参照元（公表サイトなど）。空白は拒否する
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 取引時点での登録状況。
data RegistrationStanding = StandingUnknown | StandingRegistered | StandingNotRegistered
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 確認記録から、ある日の登録状況を読む。形式が不正な番号の記録は登録の根拠にしない。
standingOn :: Day -> RegistrationCheck -> RegistrationStanding
standingOn day check
    | not (checkFormatValid check) = StandingUnknown
    | otherwise = case checkStatus check of
        RegistrationUnknown -> StandingUnknown
        RegistrationInactive -> StandingNotRegistered
        RegistrationActive from until
            | from <= day && maybe True (day <=) until -> StandingRegistered
            | otherwise -> StandingNotRegistered


-- | 適格請求書の記載事項（消費税法第57条の4第1項）。
data InvoiceItem
    = IssuerItem
    | RegistrationNumberItem
    | TransactionDateItem
    | ContentItem
    | TaxBreakdownItem
    | TotalAmountItem
    | RecipientItem
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data QualifiedInvoiceResult
    = QualifiedInvoiceComplete
    | QualifiedInvoiceIncomplete
    | QualifiedInvoiceNeedsReview
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data QualifiedInvoiceAssessment = QualifiedInvoiceAssessment {
    qiaResult :: QualifiedInvoiceResult
    , qiaMissing :: [InvoiceItem]
    , qiaNotes :: [Text]
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 記載事項の評価。第一引数は、利用者が確認済みの記載事項かどうか。
未確認の抽出値は、内容がそろっていても要確認にする。
受領者名は、受領者交付の請求書では記載事項だが、簡易適格請求書等では不要なため、
欠けていても不完全とはせず、注記に残す（yu レビュー待ち）。
-}
assessQualifiedInvoiceFields :: Bool -> DocumentFields -> QualifiedInvoiceAssessment
assessQualifiedInvoiceFields confirmed fields
    | not confirmed =
        QualifiedInvoiceAssessment
            QualifiedInvoiceNeedsReview
            missing
            ["利用者が確認していない記載事項のため、適格請求書として扱えるか要確認"]
    | not (null missing) = QualifiedInvoiceAssessment QualifiedInvoiceIncomplete missing notes
    | breakdownMismatch =
        QualifiedInvoiceAssessment
            QualifiedInvoiceNeedsReview
            []
            ("税率ごとの対価と税額の合計が合計金額と合わない" : notes)
    | otherwise = QualifiedInvoiceAssessment QualifiedInvoiceComplete [] notes
    where
        blank = maybe True (T.null . T.strip)
        missing =
            [IssuerItem | blank (dfIssuer fields)]
                <> [ RegistrationNumberItem
                   | maybe True (isNothing . mkInvoiceRegistrationNumber) (dfRegistrationNumber fields)
                   ]
                <> [TransactionDateItem | isNothing (dfTransactionDate fields)]
                <> [ContentItem | blank (dfContent fields)]
                <> [TaxBreakdownItem | maybe True null (dfTaxBreakdown fields)]
                <> [TotalAmountItem | isNothing (dfAmount fields)]
        notes = ["受領者名の記載がない（簡易適格請求書等では不要）" | blank (dfRecipient fields)]
        breakdownMismatch = case (dfAmount fields, dfTaxBreakdown fields) of
            (Just total, Just parts) ->
                sum [minor (traTaxableAmount p) + minor (traTaxAmount p) | p <- parts] /= minor total
            _ -> False
