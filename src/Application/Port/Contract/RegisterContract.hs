-- | 契約の登録（FR-CTR-001）：リクエストとレスポンス（Port）。
module Application.Port.Contract.RegisterContract
    ( RegisterContractRequest (..)
    , RegisterContractResponse (..)
    )
where

import Data.Text (Text)

import Domain.Contract (ContractInput)


newtype RegisterContractRequest = RegisterContractRequest {rcContractContent :: ContractInput}
    deriving stock (Eq, Show)


newtype RegisterContractResponse = RegisterContractResponse {responseContract :: Text}
    deriving stock (Eq, Show)
