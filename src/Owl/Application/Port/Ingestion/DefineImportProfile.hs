-- | 取込プロファイルの定義（FR-IMP-007）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.DefineImportProfile
    ( DefineImportProfileRequest (..)
    , DefineImportProfileResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.Ingestion (ProfileInput)


data DefineImportProfileRequest = DefineImportProfileRequest
    { dpName :: Text
    , dpProfile :: ProfileInput
    -- ^ 列の対応・日付と金額の形式。同じ名前で定義すると新しい版になる
    }
    deriving stock (Eq, Show)


newtype DefineImportProfileResponse = DefineImportProfileResponse {responseProfile :: Text}
    deriving stock (Eq, Show)
