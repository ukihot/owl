-- | 取引先の登録（FR-MST-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.RegisterCounterparty
    ( RegisterCounterpartyRequest (..)
    , RegisterCounterpartyResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (CounterpartyRequest)


newtype RegisterCounterpartyRequest = RegisterCounterpartyRequest {rcContent :: CounterpartyRequest}
    deriving stock (Eq, Show)


newtype RegisterCounterpartyResponse = RegisterCounterpartyResponse {responseCounterparty :: Text}
    deriving stock (Eq, Show)
