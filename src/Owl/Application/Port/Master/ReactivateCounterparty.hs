-- | 無効化した取引先の再有効化（FR-MST-004）。：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.ReactivateCounterparty
    ( ReactivateCounterpartyRequest (..)
    , ReactivateCounterpartyResponse (..)
    )
where

import Data.Text (Text)


data ReactivateCounterpartyRequest = ReactivateCounterpartyRequest
    { raCounterparty :: Text
    , raReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReactivateCounterpartyResponse = ReactivateCounterpartyResponse {responseReactivated :: Text}
    deriving stock (Eq, Show)
