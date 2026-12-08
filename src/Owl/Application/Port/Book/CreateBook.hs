-- | 帳簿の作成（UC-001, FR-BOOK-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Book.CreateBook
    ( CreateBookRequest (..)
    , CreateBookResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (OfficeRequest)
import Owl.Domain.Book.Settings (EntityKind)


data CreateBookRequest = CreateBookRequest
    { cbName :: Text
    , cbEntityName :: Text
    , cbEntityKind :: EntityKind
    , cbCurrency :: Text
    , cbTimeZone :: Text
    , cbYearStart :: Day
    , cbYearEnd :: Day
    , cbOffice :: OfficeRequest
    }
    deriving stock (Eq, Show)


newtype CreateBookResponse = CreateBookResponse {responseBook :: Text}
    deriving stock (Eq, Show)
