-- | 取引先の内容の変更（FR-MST-004）：リクエストとレスポンス（Port）。
module Application.Port.Master.ChangeCounterparty
    ( ChangeCounterpartyRequest (..)
    , ChangeCounterpartyResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (CounterpartyRequest)


data ChangeCounterpartyRequest = ChangeCounterpartyRequest
    { ccCounterparty :: Text
    , ccContent :: CounterpartyRequest
    , ccReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeCounterpartyResponse = ChangeCounterpartyResponse {responseChangedCounterparty :: Text}
    deriving stock (Eq, Show)
