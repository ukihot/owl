-- | 契約の変更（FR-CTR-002）：リクエストとレスポンス（Port）。
module Application.Port.Contract.ChangeContract
    ( ChangeContractRequest (..)
    , ChangeContractResponse (..)
    )
where

import Data.Text (Text)

import Domain.Contract (ContractInput)


data ChangeContractRequest = ChangeContractRequest {
    ccContract :: Text
    , ccContent :: ContractInput
    , ccReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeContractResponse = ChangeContractResponse {responseChangedContract :: Text}
    deriving stock (Eq, Show)
