-- | 値の詰め替え：理由・金額・通貨・内容ハッシュ・勘定科目（Port）。
module Owl.Application.Port.Resolve.Value
    ( resolveAccount
    , resolveReason
    , resolveAmount
    , resolveCurrency
    , resolveContentHash
    , resolveDateRange
    )
where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Owl.Application.Port.Resolve.Error
import Owl.Domain.Book.Account (AccountId, ChartState, accountId, findAccountByCode)
import Owl.Domain.Evidence (ContentHash, mkContentHash)
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange)
import Owl.Domain.Shared.Money (Currency (..), Money (..), Positive, mkPositive, parseCurrency)
import Owl.Domain.Shared.Reason (Reason, mkReason)


resolveAccount :: ChartState -> Text -> Either [RequestError] AccountId
resolveAccount chart code =
    maybe (Left [UnknownAccountCode code]) (Right . accountId) (findAccountByCode (T.strip code) chart)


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
