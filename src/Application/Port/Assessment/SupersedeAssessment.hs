-- | 確定済みの評価判断の改訂：リクエストとレスポンス（Port）。
module Application.Port.Assessment.SupersedeAssessment
    ( SupersedeAssessmentRequest (..)
    , SupersedeAssessmentResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (AssessmentRequest)


data SupersedeAssessmentRequest = SupersedeAssessmentRequest {
    saOld :: Text
    , saAssessment :: AssessmentRequest
    , saReason :: Text
    }
    deriving stock (Eq, Show)


newtype SupersedeAssessmentResponse = SupersedeAssessmentResponse {responseSupersedingAssessment :: Text}
    deriving stock (Eq, Show)
