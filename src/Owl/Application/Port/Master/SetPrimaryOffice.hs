-- | 主たる事業所の切替（FR-MST-001, MS1）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.SetPrimaryOffice
    ( SetPrimaryOfficeRequest (..)
    , SetPrimaryOfficeResponse (..)
    )
where

import Data.Text (Text)


data SetPrimaryOfficeRequest = SetPrimaryOfficeRequest
    { spOffice :: Text
    , spReason :: Text
    }
    deriving stock (Eq, Show)


newtype SetPrimaryOfficeResponse = SetPrimaryOfficeResponse {responsePrimaryOffice :: Text}
    deriving stock (Eq, Show)
