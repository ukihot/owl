-- | 帳簿設定の変更（FR-BOOK-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Book.ChangeBookSetting
    ( BookSettingRequest (..)
    , ChangeBookSettingRequest (..)
    , ChangeBookSettingResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.Book.Settings (EntityKind)


data BookSettingRequest
    = RenameBookTo Text
    | ChangeEntityTo Text EntityKind
    | ChangeCurrencyTo Text
    | ChangeTimeZoneTo Text
    deriving stock (Eq, Show)


-- | 会計処理に影響する設定の変更は、理由とともに履歴に残る（B3）。
data ChangeBookSettingRequest = ChangeBookSettingRequest
    { csSetting :: BookSettingRequest
    , csReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeBookSettingResponse = ChangeBookSettingResponse {responseBookName :: Text}
    deriving stock (Eq, Show)
