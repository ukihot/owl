-- | 評価判断（誤謬の評価・重要性の判断）の提案：リクエストとレスポンス（Port）。
module Owl.Application.Port.Assessment.ProposeAssessment
    ( ProposeAssessmentRequest (..)
    , ProposeAssessmentResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (AssessmentRequest)


newtype ProposeAssessmentRequest = ProposeAssessmentRequest {paAssessment :: AssessmentRequest}
    deriving stock (Eq, Show)


newtype ProposeAssessmentResponse = ProposeAssessmentResponse {responseProposedAssessment :: Text}
    deriving stock (Eq, Show)
