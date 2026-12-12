-- | 契約の解約（FR-CTR-002）：リクエストとレスポンス（Port）。
module Application.Port.Contract.TerminateContract
    ( TerminateContractRequest (..)
    , TerminateContractResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data TerminateContractRequest = TerminateContractRequest {
    tcContract :: Text
    , tcTerminatedOn :: Day
    , tcReason :: Text
    }
    deriving stock (Eq, Show)


newtype TerminateContractResponse = TerminateContractResponse {responseTerminatedContract :: Text}
    deriving stock (Eq, Show)
