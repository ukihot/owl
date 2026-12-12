-- | 契約台帳（FR-CTR-*）：リクエストとレスポンス（Port）。
module Application.Port.Contract
    ( RegisterContractRequest (..)
    , RegisterContractResponse (..)
    , ChangeContractRequest (..)
    , TerminateContractRequest (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Contract (ContractId, ContractInput)
import Domain.Shared.Reason (Reason)


newtype RegisterContractRequest = RegisterContractRequest {rcContractContent :: ContractInput}
    deriving stock (Eq, Show)


newtype RegisterContractResponse = RegisterContractResponse {responseContract :: Text}
    deriving stock (Eq, Show)


data ChangeContractRequest = ChangeContractRequest
    { ccContract :: ContractId
    , ccContent :: ContractInput
    , ccReason :: Reason
    }
    deriving stock (Eq, Show)


data TerminateContractRequest = TerminateContractRequest
    { tcContract :: ContractId
    , tcTerminatedOn :: Day
    , tcReason :: Reason
    }
    deriving stock (Eq, Show)
