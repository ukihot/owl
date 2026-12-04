-- | 提案中の評価判断の確定：リクエストとレスポンス（Port）。
module Owl.Application.Port.Assessment.ConfirmAssessment
    ( ConfirmAssessmentRequest (..)
    , ConfirmAssessmentResponse (..)
    )
where

import Data.Text (Text)


newtype ConfirmAssessmentRequest = ConfirmAssessmentRequest {caAssessment :: Text}
    deriving stock (Eq, Show)


newtype ConfirmAssessmentResponse = ConfirmAssessmentResponse {responseConfirmedAssessment :: Text}
    deriving stock (Eq, Show)
