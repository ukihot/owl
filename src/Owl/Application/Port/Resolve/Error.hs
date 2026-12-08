{- | リクエストの詰め替えで起きる問題（Port）。

業務規則の違反ではなく、リクエストの値をドメインの値にできないことを表す。
問題はまとめて利用者に示す（設計書 3.6）。
-}
module Owl.Application.Port.Resolve.Error
    ( RequestError (..)
    , Resolving
    , resolved
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Domain.Shared.Validation (Validation, failure, ok)


data RequestError
    = UnknownAccountCode Text
    | -- | 勘定科目のコードと、その科目にない補助科目のコード
      UnknownSubaccountCode Text Text
    | UnknownReference Text
    | AmbiguousReference Text [Text]
    | WrongReferenceKind Text
    | MalformedReference Text
    | TooShortReference Text
    | -- | 理由が空。どの項目かを示す
      EmptyReason Text
    | NonPositiveAmount Integer
    | UnsupportedCurrencyCode Text
    | InvalidContentHash Text
    | -- | 開始日が終了日より後
      InvalidDateRange Day Day
    deriving stock (Eq, Show)


-- | 複数の詰め替えの問題をすべて集める。
type Resolving = Validation [RequestError]


resolved :: Either [RequestError] a -> Resolving a
resolved = either failure ok
