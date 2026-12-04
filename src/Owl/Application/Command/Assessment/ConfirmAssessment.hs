-- | 提案中の評価判断の確定（FR-CHG-002, FR-CHG-003）。確定者は確定 Tx の主体。
module Owl.Application.Command.Assessment.ConfirmAssessment
    ( confirmAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Assessment.ConfirmAssessment
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayAssessmentIn, resolveAssessment)
import Owl.Domain.Assessment (AssessmentCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments)


confirmAssessment
    :: CommandEnv
    -> BookState
    -> ConfirmAssessmentRequest
    -> Either AppError (Committed ConfirmAssessmentResponse)
confirmAssessment env state request = do
    assessment <-
        requested (resolved (resolveAssessment (bookAssessments state) (caAssessment request)))
    committed <- commitCommands env state (WriteAssessment (ConfirmAssessment assessment) :| [])
    pure
        ( respond
            committed
            (ConfirmAssessmentResponse . flip displayAssessmentIn assessment . bookAssessments)
        )
