-- | 会計判断の記録（FR-DEC-001, FR-DEC-004）。提案と確定を一つの Tx で行う。
module Application.Command.Decision.RecordDecision
    ( recordDecision
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Decision.RecordDecision
import Application.Port.Resolve.Input (resolveDecisionInput, toJournalTarget)
import Application.Port.Resolve.Reference (displayDecisionIn, displayEntryIn)
import Domain.Book (BookCommand (..), BookState, bookDecisions, bookLedger)
import Domain.Decision (DecisionCommand (..), DecisionInput (..))


recordDecision
    :: CommandEnv
    -> BookState
    -> RecordDecisionRequest
    -> Either AppError (Committed RecordDecisionResponse)
recordDecision env state request = do
    input <-
        requested
            (resolveDecisionInput state (envActor env) (utctDay (envRecordedAt env)) (rdDecision request))
    committed <-
        commitCommands
            env
            state
            ( WriteDecision
                ( RecordDecision
                    decision
                    input
                    (toJournalTarget (bookLedger state) (inputOutcome input) entry spare <$> rdJournal request)
                )
                :| []
            )
    pure $
        respond committed $ \after ->
            RecordDecisionResponse
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry <$ rdJournal request)
    where
        decision = freshId 1 env
        entry = freshId 2 env
        spare = [freshId n env | n <- [3 ..]]
