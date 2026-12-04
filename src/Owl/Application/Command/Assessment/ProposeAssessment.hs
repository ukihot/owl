-- | 評価判断の提案（FR-CHG-002, FR-CHG-003）。影響期間と報告版の段階はドメインが導出して凍結する。
module Owl.Application.Command.Assessment.ProposeAssessment
    ( proposeAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Assessment.ProposeAssessment
import Owl.Application.Port.Resolve.Input (resolveAssessmentInput)
import Owl.Application.Port.Resolve.Reference (displayAssessmentIn)
import Owl.Domain.Assessment (AssessmentCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments)


proposeAssessment
    :: CommandEnv
    -> BookState
    -> ProposeAssessmentRequest
    -> Either AppError (Committed ProposeAssessmentResponse)
proposeAssessment env state request = do
    input <-
        requested
            ( resolveAssessmentInput
                state
                (envActor env)
                (utctDay (envRecordedAt env))
                (factKnowledge env)
                (paAssessment request)
            )
    committed <- commitCommands env state (WriteAssessment (ProposeAssessment assessment input) :| [])
    pure
        ( respond
            committed
            (ProposeAssessmentResponse . flip displayAssessmentIn assessment . bookAssessments)
        )
    where
        assessment = freshId 1 env
