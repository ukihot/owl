-- | 課税期間ごとの納税者の属性（設計書 6.18.1, FR-TXP-002）。値オブジェクトと、その自己検証。
module Owl.Domain.Taxpayer.Profile
    ( TaxPeriodId
    , mkTaxPeriodId
    , taxPeriodText
    , Filing (..)
    , ConsumptionTaxStatus (..)
    , InvoiceRegistration (..)
    , PeriodProfile (..)
    , ProfileRecord (..)
    , overlapsProfile
    , isCalendarYearPeriod
    , hasValidBaseAmounts
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Owl.Domain.Counterparty (InvoiceRegistrationNumber)
import Owl.Domain.LegalRule (RuleSetVersion, TaxpayerType (..))
import Owl.Domain.Period.FiscalYear (FiscalYearId)
import Owl.Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Owl.Domain.Shared.Reason (Reason)


-- | 課税期間の識別子（例：@TP2027@）。空でない文字列。
newtype TaxPeriodId = TaxPeriodId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


mkTaxPeriodId :: Text -> Maybe TaxPeriodId
mkTaxPeriodId t
    | T.null (T.strip t) = Nothing
    | otherwise = Just (TaxPeriodId (T.strip t))


taxPeriodText :: TaxPeriodId -> Text
taxPeriodText (TaxPeriodId t) = t


-- | 税法の管轄。初期は日本だけ。
data Jurisdiction = JP
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data TaxpayerInput = TaxpayerInput
    { legalName :: Text
    , businessName :: Maybe Text
    , jurisdiction :: Jurisdiction
    }
    deriving stock (Data, Eq, Generic, Show)


data Filing = BlueReturn | WhiteReturn
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data ConsumptionTaxStatus = TaxableBusiness | ExemptBusiness
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 適格請求書発行事業者の登録（登録番号と登録日）。
data InvoiceRegistration = Registered InvoiceRegistrationNumber Day | NotRegistered
    deriving stock (Data, Eq, Generic, Show)


-- | 課税期間ごとの納税者の属性（FR-TXP-002）。値オブジェクト。
data PeriodProfile = PeriodProfile
    { profilePeriod :: TaxPeriodId
    , profileRange :: DateRange
    , profileTaxpayerType :: TaxpayerType
    , profileFiling :: Filing
    , profileConsumptionTax :: ConsumptionTaxStatus
    , profileInvoice :: InvoiceRegistration
    , profileFiscalYear :: FiscalYearId
    , profileRules :: RuleSetVersion
    -- ^ この課税期間の判定に使う規則の組の版（帳簿が採用したもの。TP5）
    , profileBaseTaxableSales :: Maybe Money
    -- ^ 基準期間の課税売上高（消費税）。分からなければ 'Nothing'（判定は要確認）
    , profileBaseSales :: Maybe Money
    -- ^ 基準期間の売上高（電子帳簿保存法。非課税売上を含む）。分からなければ 'Nothing'
    , profileFilingExtension :: Int
    -- ^ 確定申告書の提出期限の延長の月数（法人。延長していなければ 0）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 属性の記録。訂正は理由を持つ新しい記録で、前の記録を残す（TP2）。
data ProfileRecord = ProfileRecord
    { recordedProfile :: PeriodProfile
    , recordedCorrection :: Maybe Reason
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 二つの課税期間の期間が重なる（TP1）。
overlapsProfile :: PeriodProfile -> PeriodProfile -> Bool
overlapsProfile a b =
    rangeStart (profileRange a) <= rangeEnd (profileRange b)
        && rangeStart (profileRange b) <= rangeEnd (profileRange a)


-- | 個人事業者の課税期間は暦年。法人は事業年度なので常に真。
isCalendarYearPeriod :: PeriodProfile -> Bool
isCalendarYearPeriod p = case profileTaxpayerType p of
    IndividualBusiness ->
        let
            (y, _, _) = toGregorian (rangeStart (profileRange p))
        in
            rangeStart (profileRange p) == fromGregorian y 1 1
                && rangeEnd (profileRange p) == fromGregorian y 12 31
    Corporation -> True


-- | 基準期間の値は円で、負でない。
hasValidBaseAmounts :: PeriodProfile -> Bool
hasValidBaseAmounts p = all valid (profileBaseTaxableSales p) && all valid (profileBaseSales p)
    where
        valid m = currency m == JPY && minor m >= 0
