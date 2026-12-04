{- | 確定済みの会計判断の置換え（FR-DEC-006）。新しい判断を確定し、元の判断は置換えの理由とともに残る。
元の判断から作られた仕訳の取消は、別の操作で行う。
-}
module Owl.Application.Command.Decision.SupersedeDecision
    ( supersedeDecision
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Decision.SupersedeDecision
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveDecisionInput, toJournalTarget)
import Owl.Application.Port.Resolve.Reference (displayDecisionIn, displayEntryIn, resolveDecision)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookDecisions, bookLedger)
import Owl.Domain.Decision (DecisionCommand (..), DecisionInput (..))


supersedeDecision
    :: CommandEnv
    -> BookState
    -> SupersedeDecisionRequest
    -> Either AppError (Committed SupersedeDecisionResponse)
supersedeDecision env state request = do
    (old, input, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveDecision (bookDecisions state) (sdOld request))
                <*> resolveDecisionInput state (envActor env) (utctDay (envRecordedAt env)) (sdDecision request)
                <*> resolved (resolveReason "reason" (sdReason request))
            )
    committed <-
        commitCommands env state $
            WriteDecision
                ( SupersedeDecision
                    old
                    decision
                    input
                    reason
                    (toJournalTarget (bookLedger state) (inputOutcome input) entry spare <$> sdJournal request)
                )
                :| []
    pure $
        respond committed $ \after ->
            SupersedeDecisionResponse
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry <$ sdJournal request)
    where
        decision = freshId 1 env
        entry = freshId 2 env
        spare = [freshId n env | n <- [3 ..]]
