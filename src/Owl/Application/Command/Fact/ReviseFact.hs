{- | 確定済みの経済的事実の改訂（FR-EVT-006）。以前の版は残り、改訂の理由とともに履歴になる。
この事実を根拠とする確定済みの判断は、見直しが必要なものとして応答に含める（FR-COR-010）。
-}
module Owl.Application.Command.Fact.ReviseFact
    ( reviseFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.ReviseFact
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveFactContent)
import Owl.Application.Port.Resolve.Reference (displayDecisionIn, displayFactIn, resolveFact)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments, bookDecisions, bookFacts)
import Owl.Domain.Decision (StaleReason (..), staleDecisions)
import Owl.Domain.Fact (FactCommand (..), FactId, currentRevision, findFact, revisionNumber)

import Owl.Domain.Assessment qualified as A


reviseFact
    :: CommandEnv -> BookState -> ReviseFactRequest -> Either AppError (Committed ReviseFactResponse)
reviseFact env state request = do
    (fact, content, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveFact (bookFacts state) (rvfFact request))
                <*> resolveFactContent state (rvfContent request)
                <*> resolved (resolveReason "reason" (rvfReason request))
            )
    committed <-
        commitCommands
            env
            state
            ( WriteFact
                (ReviseFact (factKnowledge env (rvfKnownOn request)) fact (rvfKind request) content reason)
                :| []
            )
    pure $
        respond committed $ \after ->
            ReviseFactResponse
                { responseRevisedFact = displayFactIn (bookFacts after) fact
                , responseRevision = maybe 0 (revisionNumber . currentRevision) (findFact fact (bookFacts after))
                , responseStaleDecisions = staleDecisionsOf fact after
                }


-- | この事実を根拠とし、見直しが必要になった確定済みの判断。
staleDecisionsOf :: FactId -> BookState -> [Text]
staleDecisionsOf fact after =
    [ displayDecisionIn (bookDecisions after) decision
    | (decision, reason) <-
        staleDecisions (bookFacts after) (A.isConfirmedError (bookAssessments after)) (bookDecisions after)
    , staleFact reason == Just fact
    ]
    where
        staleFact = \case
            FactRevisionChanged f _ _ -> Just f
            DecisionFactRetracted f -> Just f
            DecisionFactMissing f -> Just f
            ErrorAssessmentNotCurrent _ -> Nothing
