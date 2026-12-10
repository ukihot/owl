-- | 提案中の評価判断の取下げ。提案は取下げの理由とともに残る。
module Application.Command.Assessment.WithdrawAssessment
    ( withdrawAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Assessment.WithdrawAssessment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayAssessmentIn, resolveAssessment)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Assessment (AssessmentCommand (..))
import Domain.Book (BookCommand (..), BookState, bookAssessments)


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
