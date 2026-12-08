-- | 値の詰め替え：理由・金額・通貨・内容ハッシュ・勘定科目（Port）。
module Owl.Application.Port.Resolve.Value
    ( resolveAccount
    , resolveSubaccount
    , resolveSubaccountCode
    , resolveReason
    , resolveAmount
    , resolveCurrency
    , resolveContentHash
    , resolveDateRange
    )
where

import Data.Bifunctor (first)
import Data.Foldable (find)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Owl.Application.Port.Resolve.Error
import Owl.Domain.Book.Account
    ( AccountId
    , ChartState
    , SubaccountId
    , accountId
    , findAccount
    , findAccountByCode
    , subaccountCode
    , subaccountId
    , subaccountsOf
    )
import Owl.Domain.Evidence (ContentHash, mkContentHash)
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange)
import Owl.Domain.Shared.Money (Currency (..), Money (..), Positive, mkPositive, parseCurrency)
import Owl.Domain.Shared.Reason (Reason, mkReason)


resolveAccount :: ChartState -> Text -> Either [RequestError] AccountId
resolveAccount chart code =
    maybe (Left [UnknownAccountCode code]) (Right . accountId) (findAccountByCode (T.strip code) chart)


-- | 補助科目は、親の勘定科目の中のコードで指定する（無効化したものも解決し、使えるかはドメインが判断する）。
resolveSubaccount :: ChartState -> AccountId -> Text -> Text -> Either [RequestError] SubaccountId
resolveSubaccount chart account accountCode code =
    maybe (Left [UnknownSubaccountCode accountCode code]) (Right . subaccountId) $
        find ((== T.strip code) . subaccountCode) . subaccountsOf =<< findAccount account chart


-- | 勘定科目のコードと、その中の補助科目のコード。
resolveSubaccountCode
    :: ChartState -> Text -> Text -> Either [RequestError] (AccountId, SubaccountId)
resolveSubaccountCode chart accountCode code = do
    account <- resolveAccount chart accountCode
    (account,) <$> resolveSubaccount chart account accountCode code


-- | 空の理由は、どの項目が空かを示して拒否する。
resolveReason :: Text -> Text -> Either [RequestError] Reason
resolveReason field = first (const [EmptyReason field]) . mkReason


-- | 機能通貨（JPY）の正の金額。
resolveAmount :: Integer -> Either [RequestError] Positive
resolveAmount n = first (const [NonPositiveAmount n]) (mkPositive (Money JPY n))


resolveCurrency :: Text -> Either [RequestError] Currency
resolveCurrency code = first (const [UnsupportedCurrencyCode code]) (parseCurrency code)


resolveContentHash :: Text -> Either [RequestError] ContentHash
resolveContentHash text = first (const [InvalidContentHash text]) (mkContentHash text)


resolveDateRange :: Day -> Day -> Either [RequestError] DateRange
resolveDateRange start end = maybe (Left [InvalidDateRange start end]) Right (mkDateRange start end)
