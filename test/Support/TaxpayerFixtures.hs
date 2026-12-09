-- | 課税期間の属性の組立て（納税者・法定保存・税務のテスト）。失敗はテストの失敗として報告する。
module Support.TaxpayerFixtures
    ( rangeOf
    , calendarYear
    , registration
    , individualProfile
    , corporateProfile
    , bundledVersion
    , periodId
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)

import Data.Text qualified as T

import Owl.Domain.Counterparty (mkInvoiceRegistrationNumber)
import Owl.Domain.LegalRule (RuleSetVersion, TaxpayerType (..), mkRuleSetVersion)
import Owl.Domain.Period.FiscalYear (FiscalYearId (..))
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange)
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Owl.Domain.Taxpayer


rangeOf :: MonadFail m => Day -> Day -> m DateRange
rangeOf a b = maybe (fail ("range: " <> show (a, b))) pure (mkDateRange a b)


calendarYear :: MonadFail m => Integer -> m DateRange
calendarYear y = rangeOf (fromGregorian y 1 1) (fromGregorian y 12 31)


registration :: MonadFail m => Day -> m InvoiceRegistration
registration since =
    maybe
        (fail "registration number")
        (pure . (`Registered` since))
        (mkInvoiceRegistrationNumber "T1234567890123")


periodId :: MonadFail m => Text -> m TaxPeriodId
periodId t = maybe (fail ("tax period id: " <> show t)) pure (mkTaxPeriodId t)


-- | 同梱する規則の組の版（@rules/jp/rule-set.toml@ と同じ）。
bundledVersion :: MonadFail m => m RuleSetVersion
bundledVersion = maybe (fail "rule set version") pure (mkRuleSetVersion "jp-2026.12")


-- | 個人事業者の暦年の課税期間：青色申告・課税事業者・その年の初日から登録・基準期間の課税売上高と売上高は 800 万円。
individualProfile :: MonadFail m => Integer -> m PeriodProfile
individualProfile y = do
    range <- calendarYear y
    registered <- registration (fromGregorian y 1 1)
    version <- bundledVersion
    p <- periodId ("TP" <> T.show y)
    pure
        PeriodProfile
            { profilePeriod = p
            , profileRange = range
            , profileTaxpayerType = IndividualBusiness
            , profileFiling = BlueReturn
            , profileConsumptionTax = TaxableBusiness
            , profileInvoice = registered
            , profileFiscalYear = FiscalYearId ("FY" <> T.show y)
            , profileRules = version
            , profileBaseTaxableSales = Just (Money JPY 8000000)
            , profileBaseSales = Just (Money JPY 8000000)
            , profileFilingExtension = 0
            }


-- | 法人の事業年度（開始日と終了日）の課税期間。その他は 'individualProfile' と同じ。
corporateProfile :: MonadFail m => Text -> Day -> Day -> m PeriodProfile
corporateProfile name from to = do
    range <- rangeOf from to
    registered <- registration from
    version <- bundledVersion
    p <- periodId name
    pure
        PeriodProfile
            { profilePeriod = p
            , profileRange = range
            , profileTaxpayerType = Corporation
            , profileFiling = BlueReturn
            , profileConsumptionTax = TaxableBusiness
            , profileInvoice = registered
            , profileFiscalYear = FiscalYearId name
            , profileRules = version
            , profileBaseTaxableSales = Just (Money JPY 8000000)
            , profileBaseSales = Just (Money JPY 8000000)
            , profileFilingExtension = 0
            }
