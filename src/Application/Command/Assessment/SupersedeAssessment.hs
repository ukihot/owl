-- | 確定済みの評価判断の改訂。新しい評価を提案・確定し、旧評価は改訂の理由とともに残る。
module Application.Command.Assessment.SupersedeAssessment
    ( supersedeAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Assessment.SupersedeAssessment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveAssessmentInput)
import Application.Port.Resolve.Reference (displayAssessmentIn, resolveAssessment)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Assessment (AssessmentCommand (..))
import Domain.Book (BookCommand (..), BookState, bookAssessments)


supersedeAssessment
    :: CommandEnv
    -> BookState
    -> SupersedeAssessmentRequest
    -> Either AppError (Committed SupersedeAssessmentResponse)
supersedeAssessment env state request = do
    (old, input, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveAssessment (bookAssessments state) (saOld request))
                <*> resolveAssessmentInput
                    state
                    (envActor env)
                    (utctDay (envRecordedAt env))
                    (factKnowledge env)
                    (saAssessment request)
                <*> resolved (resolveReason "reason" (saReason request))
            )
    committed <-
        commitCommands env state (WriteAssessment (SupersedeAssessment old assessment input reason) :| [])
    pure
        ( respond
            committed
            (SupersedeAssessmentResponse . flip displayAssessmentIn assessment . bookAssessments)
        )
    where
        assessment = freshId 1 env
