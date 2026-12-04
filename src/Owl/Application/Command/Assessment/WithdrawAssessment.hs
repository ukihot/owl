-- | 提案中の評価判断の取下げ。提案は取下げの理由とともに残る。
module Owl.Application.Command.Assessment.WithdrawAssessment
    ( withdrawAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Assessment.WithdrawAssessment
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayAssessmentIn, resolveAssessment)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Assessment (AssessmentCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments)


withdrawAssessment
    :: CommandEnv
    -> BookState
    -> WithdrawAssessmentRequest
    -> Either AppError (Committed WithdrawAssessmentResponse)
withdrawAssessment env state request = do
    (assessment, reason) <-
        requested
            ( (,)
                <$> resolved (resolveAssessment (bookAssessments state) (waAssessment request))
                <*> resolved (resolveReason "reason" (waReason request))
            )
    committed <- commitCommands env state (WriteAssessment (WithdrawAssessment assessment reason) :| [])
    pure
        ( respond
            committed
            (WithdrawAssessmentResponse . flip displayAssessmentIn assessment . bookAssessments)
        )
