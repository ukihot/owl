-- | 提案中の会計判断の確定（FR-DEC-004）。仕訳を伴う判断は、同じ Tx で仕訳を作る。
module Owl.Application.Command.Decision.ConfirmDecision
    ( confirmDecision
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Decision.ConfirmDecision
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (toJournalTarget)
import Owl.Application.Port.Resolve.Reference (displayDecisionIn, displayEntryIn, resolveDecision)
import Owl.Domain.Book (BookCommand (..), BookState, bookDecisions, bookLedger)
import Owl.Domain.Decision (DecisionCommand (..), Outcome (..), decisionOutcome, findDecision)


confirmDecision
    :: CommandEnv
    -> BookState
    -> ConfirmDecisionRequest
    -> Either AppError (Committed ConfirmDecisionResponse)
confirmDecision env state request = do
    decision <- requested (resolved (resolveDecision (bookDecisions state) (cdDecision request)))
    committed <-
        commitCommands
            env
            state
            ( WriteDecision
                ( ConfirmDecision
                    decision
                    (toJournalTarget (bookLedger state) (outcomeOf decision) entry spare <$> cdJournal request)
                )
                :| []
            )
    pure $
        respond committed $ \after ->
            ConfirmDecisionResponse
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry <$ cdJournal request)
    where
        entry = freshId 1 env
        spare = [freshId n env | n <- [2 ..]]
        outcomeOf i = maybe (NoPosting Nothing) decisionOutcome (findDecision i (bookDecisions state))
