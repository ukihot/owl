-- | 事業所の名称・所在地・開設日の変更（FR-MST-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.ChangeOffice
    ( ChangeOfficeRequest (..)
    , ChangeOfficeResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (OfficeRequest)


data ChangeOfficeRequest = ChangeOfficeRequest
    { coOffice :: Text
    , coContent :: OfficeRequest
    , coReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeOfficeResponse = ChangeOfficeResponse {responseChangedOffice :: Text}
    deriving stock (Eq, Show)
