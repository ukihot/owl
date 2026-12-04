-- | 提案中の評価判断の取下げ：リクエストとレスポンス（Port）。
module Owl.Application.Port.Assessment.WithdrawAssessment
    ( WithdrawAssessmentRequest (..)
    , WithdrawAssessmentResponse (..)
    )
where

import Data.Text (Text)


data WithdrawAssessmentRequest = WithdrawAssessmentRequest
    { waAssessment :: Text
    , waReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawAssessmentResponse = WithdrawAssessmentResponse {responseWithdrawnAssessment :: Text}
    deriving stock (Eq, Show)
