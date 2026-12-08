-- | 事業所の登録（FR-MST-001）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.RegisterOffice
    ( RegisterOfficeRequest (..)
    , RegisterOfficeResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (OfficeRequest)


newtype RegisterOfficeRequest = RegisterOfficeRequest {roOffice :: OfficeRequest}
    deriving stock (Eq, Show)


newtype RegisterOfficeResponse = RegisterOfficeResponse {responseOffice :: Text}
    deriving stock (Eq, Show)
