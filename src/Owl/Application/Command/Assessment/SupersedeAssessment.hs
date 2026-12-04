-- | 確定済みの評価判断の改訂。新しい評価を提案・確定し、旧評価は改訂の理由とともに残る。
module Owl.Application.Command.Assessment.SupersedeAssessment
    ( supersedeAssessment
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Assessment.SupersedeAssessment
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveAssessmentInput)
import Owl.Application.Port.Resolve.Reference (displayAssessmentIn, resolveAssessment)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Assessment (AssessmentCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments)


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
