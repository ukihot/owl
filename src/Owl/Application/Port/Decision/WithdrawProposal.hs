-- | 提案中の会計判断の取下げ：リクエストとレスポンス（Port）。
module Owl.Application.Port.Decision.WithdrawProposal
    ( WithdrawProposalRequest (..)
    , WithdrawProposalResponse (..)
    )
where

import Data.Text (Text)


data WithdrawProposalRequest = WithdrawProposalRequest
    { wpDecision :: Text
    , wpReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawProposalResponse = WithdrawProposalResponse {responseWithdrawnDecision :: Text}
    deriving stock (Eq, Show)
