-- | 会計判断の提案（FR-DEC-001）。仕訳は確定時に作る。
module Application.Command.Decision.ProposeDecision
    ( proposeDecision
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Decision.ProposeDecision
import Application.Port.Resolve.Input (resolveDecisionInput)
import Application.Port.Resolve.Reference (displayDecisionIn)
import Domain.Book (BookCommand (..), BookState, bookDecisions)
import Domain.Decision (DecisionCommand (..))


proposeDecision
    :: CommandEnv
    -> BookState
    -> ProposeDecisionRequest
    -> Either AppError (Committed ProposeDecisionResponse)
proposeDecision env state request = do
    input <-
        requested
            (resolveDecisionInput state (envActor env) (utctDay (envRecordedAt env)) (pdDecision request))
    committed <- commitCommands env state (WriteDecision (ProposeDecision decision input) :| [])
    pure (respond committed (ProposeDecisionResponse . flip displayDecisionIn decision . bookDecisions))
    where
        decision = freshId 1 env
