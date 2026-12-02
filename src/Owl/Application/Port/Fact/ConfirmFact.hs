-- | 下書きの経済的事実の確定（FR-EVT-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.ConfirmFact
    ( ConfirmFactRequest (..)
    , ConfirmFactResponse (..)
    )
where

import Data.Text (Text)


data ConfirmFactRequest = ConfirmFactRequest
    { cfFact :: Text
    }
    deriving stock (Eq, Show)


newtype ConfirmFactResponse = ConfirmFactResponse {responseConfirmedFact :: Text}
    deriving stock (Eq, Show)
