{- | 経済的事実の取下げ（FR-EVT-008）。事実は理由付きの状態として残る。
この事実を根拠とする確定済みの判断は、見直しが必要なものとして応答に含める。
-}
module Owl.Application.Command.Fact.RetractFact
    ( retractFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.RetractFact
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayDecisionIn, displayFactIn, resolveFact)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookAssessments, bookDecisions, bookFacts)
import Owl.Domain.Decision (StaleReason (..), staleDecisions)
import Owl.Domain.Fact (FactCommand (..), FactId)

import Owl.Domain.Assessment qualified as A


retractFact
    :: CommandEnv -> BookState -> RetractFactRequest -> Either AppError (Committed RetractFactResponse)
retractFact env state request = do
    (fact, reason) <-
        requested
            ( (,)
                <$> resolved (resolveFact (bookFacts state) (rtfFact request))
                <*> resolved (resolveReason "reason" (rtfReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteFact (RetractFact (factKnowledge env (rtfKnownOn request)) fact reason) :| [])
    pure $
        respond committed $ \after ->
            RetractFactResponse
                { responseRetractedFact = displayFactIn (bookFacts after) fact
                , responseRetractStaleDecisions = staleDecisionsOf fact after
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
